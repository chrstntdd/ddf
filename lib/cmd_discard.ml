type outcome = Moved | Failed_with of string | Refused_by of Guard.reason

type session = {
  ctx : Ctx.t;
  db : Events.db;
  store : Store.t;
  op_id : Ids.t;
  force : bool;
}

let missing_message = Unix.error_message Unix.ENOENT

let append s ~kind ~item_id ~src ~dest ~detail =
  Events.append s.db
    {
      ts = s.ctx.now ();
      op_id = s.op_id;
      item_id = Some item_id;
      kind;
      src;
      dest;
      cwd = s.ctx.cwd;
      argv = Ctx.command_line s.ctx;
      detail;
    }

let record_failure s ~item_id ~src ~detail =
  match
    append s ~kind:Events.Discard_failed ~item_id ~src ~dest:None
      ~detail:(Some detail)
  with
  | Ok () -> ()
  | Error e ->
      Report.print s.ctx
        (Report.make "LOG WRITE FAILED"
           Report.
             [
               Text
                 (Printf.sprintf
                    "I could not record this failure in the event log at %s:"
                    s.store.root);
               Indented [ e ];
             ])

let fail s ~item_id ~src ~detail report =
  Report.print s.ctx report;
  record_failure s ~item_id ~src ~detail;
  Failed_with detail

let not_found arg =
  Report.make "PATH NOT FOUND"
    Report.[ Text (Printf.sprintf "I cannot find '%s'." arg) ]

let cannot_discard arg detail =
  Report.make "CANNOT DISCARD"
    Report.
      [
        Text (Printf.sprintf "I could not discard '%s':" arg);
        Indented [ detail ];
      ]

let cross_volume arg =
  Report.make "DIFFERENT VOLUME"
    Report.
      [
        Text
          (Printf.sprintf
             "'%s' is on a different volume than the graveyard. I only move \
              files within one volume, which is what keeps a discard instant."
             arg);
        Text
          (Printf.sprintf
             "Hint: Point %s at a directory on the same volume as the path."
             Env.ddf_home.name);
      ]

let unlogged ~arg ~src ~dest e =
  Report.make "LOG WRITE FAILED"
    Report.
      [
        Text
          (Printf.sprintf
             "I moved '%s' into the graveyard, but could not record it in the \
              event log:"
             arg);
        Indented [ e ];
        Text "Undo will not find it. To put it back yourself, run:";
        Indented
          [
            Printf.sprintf "mv %s %s" (Command.shell_word dest)
              (Command.shell_word src);
          ];
      ]

let refusal arg reason =
  let because =
    Report.Text
      (Printf.sprintf "I will not discard '%s' because %s." arg
         (Guard.describe reason))
  in
  let hint : Report.block list =
    match reason with
    | Root | Home -> []
    | Store_dir ->
        [
          Text "To empty the graveyard, run:";
          Indented
            [
              Command.to_shell
                (Purge { yes = false; anywhere = true; targets = [] });
            ];
        ]
    | Cwd_or_ancestor | Home_toplevel | Git_root ->
        [
          Text "If you are sure, run:";
          Indented
            [ Command.to_shell (Discard { force = true; paths = [ arg ] }) ];
        ]
  in
  Report.make "PROTECTED PATH" (because :: hint)

let refuse s ~item_id ~arg ~src reason =
  Report.print s.ctx (refusal arg reason);
  record_failure s ~item_id ~src:(Some src) ~detail:(Guard.describe reason);
  Refused_by reason

let move s ~item_id ~arg src =
  let dir = Filename.concat s.store.graveyard (Ids.to_string item_id) in
  let dest = Filename.concat dir (Filename.basename src) in
  let attempt =
    try
      Unix.mkdir dir 0o755;
      Unix.rename src dest;
      Ok ()
    with Unix.Unix_error (e, _, _) -> Error e
  in
  match attempt with
  | Ok () -> (
      match
        append s ~kind:Events.Discarded ~item_id ~src:(Some src)
          ~dest:(Some dest) ~detail:None
      with
      | Ok () -> Moved
      | Error e ->
          let detail =
            Printf.sprintf "moved to %s but the event log write failed: %s" dest
              e
          in
          fail s ~item_id ~src:(Some src) ~detail (unlogged ~arg ~src ~dest e))
  | Error e ->
      (try Unix.rmdir dir with Unix.Unix_error _ -> ());
      let detail = Unix.error_message e in
      let report =
        if e = Unix.EXDEV then cross_volume arg else cannot_discard arg detail
      in
      fail s ~item_id ~src:(Some src) ~detail report

let exists_at path =
  match Unix.lstat path with _ -> true | exception Unix.Unix_error _ -> false

let discard_resolved s ~item_id ~arg src =
  if not (exists_at src) then
    fail s ~item_id ~src:(Some src) ~detail:missing_message (not_found arg)
  else
    let reason =
      if s.force then None
      else Guard.check ~home:s.ctx.home ~cwd:s.ctx.cwd ~store:s.store src
    in
    match reason with
    | Some reason -> refuse s ~item_id ~arg ~src reason
    | None -> move s ~item_id ~arg src

let discard_one s arg =
  let item_id = Ids.generate () in
  match Paths.resolve_src ~cwd:s.ctx.cwd arg with
  | Ok src -> discard_resolved s ~item_id ~arg src
  | Error message when message = missing_message ->
      fail s ~item_id ~src:None ~detail:message (not_found arg)
  | Error message ->
      fail s ~item_id ~src:None ~detail:message (cannot_discard arg message)

let count_moved outcomes =
  List.length (List.filter (fun o -> o = Moved) outcomes)

let exit_code outcomes : Ctx.Exit_code.outcome =
  if List.for_all (( = ) Moved) outcomes then `Ok else `Failed

let log_ids db =
  List.concat_map
    (fun (e : Events.t) -> e.event.op_id :: Option.to_list e.event.item_id)
    (Events.all db)

let summary (ctx : Ctx.t) (store : Store.t) ~short ~moved =
  let noun = if moved = 1 then "item" else "items" in
  let target =
    match Store.label store with
    | None -> ""
    | Some root ->
        " → "
        ^ Paths.display ~cwd:ctx.cwd
            (try Unix.realpath root with Unix.Unix_error _ -> root)
  in
  Printf.sprintf "discarded %d %s%s (op %s) · undo: %s" moved noun target short
    (Command.to_shell (Undo { targets = [ short ] }))

let run_in_store (ctx : Ctx.t) store ~force args db =
  let op_id = Ids.generate () in
  let s = { ctx; db; store; op_id; force } in
  let outcomes =
    List.rev (List.fold_left (fun acc a -> discard_one s a :: acc) [] args)
  in
  let moved = count_moved outcomes in
  (if moved > 0 then
     let short = Ids.short ~all:(log_ids db) op_id in
     ctx.err (summary ctx store ~short ~moved));
  (outcomes, moved)

let run (ctx : Ctx.t) ~force args : Ctx.Exit_code.outcome =
  let store = Store.resolve ctx in
  match Store.ensure store with
  | Error report ->
      Report.print ctx report;
      `Failed
  | Ok () -> (
      match
        Events.with_db store.db (fun db ->
            run_in_store ctx store ~force args db)
      with
      | Error message ->
          Report.print ctx
            (Report.make "CANNOT OPEN LOG"
               Report.
                 [
                   Text
                     (Printf.sprintf
                        "I could not open the event log at %s, so I left \
                         everything in place:"
                        store.db);
                   Indented [ message ];
                 ]);
          `Failed
      | Ok (outcomes, moved) ->
          if moved > 0 then Gc.maybe_spawn ctx store;
          exit_code outcomes)
