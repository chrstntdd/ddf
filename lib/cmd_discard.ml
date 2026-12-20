open! Import

type session = { ctx : Ctx.t; db : Events.db; store : Store.t; force : bool }

let append s ~kind ~item_id ~src ~dest ~detail =
  Events.append s.db
    (Events.make s.ctx ~item_id
       ?src:(Option.map Paths.to_string src)
       ?dest ?detail kind)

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
                    (Paths.to_string s.store.root));
               Indented [ e ];
             ])

let fail s ~item_id ~src ~detail report =
  Report.print s.ctx report;
  record_failure s ~item_id ~src ~detail

let read_as_path_hint arg =
  Report.Text
    (Printf.sprintf "Hint: I read '%s' as a path. The commands are %s." arg
       (String.concat ", " Command.subcommands))

let not_found ~first arg =
  let hint =
    if first && not (String.contains arg '/') then [ read_as_path_hint arg ]
    else []
  in
  Report.make "PATH NOT FOUND"
    (Report.Text (Printf.sprintf "I cannot find '%s'." arg) :: hint)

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

let move s ~item_id ~arg src =
  let dir =
    Paths.to_string (Paths.child s.store.graveyard (Ids.to_string item_id))
  in
  let path = Paths.to_string src in
  let dest = Filename.concat dir (Filename.basename path) in
  let attempt =
    try
      Unix.mkdir dir 0o755;
      Unix.rename path dest;
      Ok ()
    with Unix.Unix_error (e, _, _) -> Error e
  in
  match attempt with
  | Ok () -> (
      match
        append s ~kind:Events.Discarded ~item_id ~src:(Some src)
          ~dest:(Some dest) ~detail:None
      with
      | Ok () -> true
      | Error e ->
          let detail =
            Printf.sprintf "moved to %s but the event log write failed: %s" dest
              e
          in
          fail s ~item_id ~src:(Some src) ~detail
            (unlogged ~arg ~src:path ~dest e);
          false)
  | Error e ->
      (try Unix.rmdir dir with Unix.Unix_error _ -> ());
      let detail = Unix.error_message e in
      let report =
        match e with
        | Unix.EXDEV -> cross_volume arg
        | _ -> cannot_discard arg detail
      in
      fail s ~item_id ~src:(Some src) ~detail report;
      false

type failure = {
  item_id : Ids.t;
  src : Paths.t option;
  detail : string;
  report : Report.t;
}

type ready = { arg : string; item_id : Ids.t; src : Paths.t }

let preflight s ~first arg : (ready, failure) result =
  let item_id = Ids.generate () in
  let failure ?src ~detail report = Error { item_id; src; detail; report } in
  match Paths.resolve_src ~cwd:s.ctx.cwd arg with
  | Error Unix.ENOENT ->
      failure ~detail:(Unix.error_message ENOENT) (not_found ~first arg)
  | Error e ->
      let message = Unix.error_message e in
      failure ~detail:message (cannot_discard arg message)
  | Ok src when not (Fs.exists (Paths.to_string src)) ->
      failure ~src ~detail:(Unix.error_message ENOENT) (not_found ~first arg)
  | Ok src -> (
      let reason =
        if s.force then None
        else Guard.check ~home:s.ctx.home ~cwd:s.ctx.cwd ~store:s.store src
      in
      match reason with
      | Some reason ->
          failure ~src ~detail:(Guard.describe reason) (refusal arg reason)
      | None -> Ok { arg; item_id; src })

let preflight_all s args =
  List.mapi (fun i arg -> preflight s ~first:(i = 0) arg) args

let refuse_batch s results =
  List.iter
    (function
      | Ok _ -> ()
      | Error f ->
          Report.print s.ctx f.report;
          record_failure s ~item_id:f.item_id ~src:f.src ~detail:f.detail)
    results

let short_op_id db op_id =
  match Events.all db with
  | Error _ -> Ids.to_string op_id
  | Ok events ->
      let all =
        List.concat_map
          (fun (e : Events.t) ->
            e.event.op_id :: Option.to_list e.event.item_id)
          events
      in
      Ids.shortener all op_id

let summary (ctx : Ctx.t) (store : Store.t) ~short ~moved =
  let noun = if moved = 1 then "item" else "items" in
  let target =
    match Store.label store with
    | None -> ""
    | Some root -> " → " ^ Paths.display ~cwd:ctx.cwd root
  in
  Printf.sprintf "discarded %d %s%s (op %s) · undo: %s" moved noun target short
    (Command.to_shell (Undo { targets = [ short ] }))

let skip_note (r : ready) ~(by : ready) =
  if Paths.equal r.src by.src then
    Printf.sprintf "skipped '%s': it names '%s' again" r.arg by.arg
  else Printf.sprintf "skipped '%s': it moves with '%s'" r.arg by.arg

(* A path inside another path of the batch moves with it, and a path named
   twice moves once. Dropping them first keeps one item per tree, so undo puts
   the tree back whole. *)
let collapse (ctx : Ctx.t) ready =
  let kept, dropped = Paths.drop_covered (fun (r : ready) -> r.src) ready in
  List.iter (fun (r, by) -> ctx.err (skip_note r ~by)) dropped;
  kept

let run_in_store (ctx : Ctx.t) store ~force args db =
  let s = { ctx; db; store; force } in
  let results = preflight_all s args in
  let ready = List.filter_map Result.to_option results in
  let wanted, moved =
    if List.length ready < List.length results then (
      refuse_batch s results;
      (List.length args, 0))
    else
      let kept = collapse ctx ready in
      ( List.length kept,
        List.length
          (List.filter
             (fun (r : ready) -> move s ~item_id:r.item_id ~arg:r.arg r.src)
             kept) )
  in
  (if moved > 0 then
     let short = short_op_id db ctx.op_id in
     ctx.err (summary ctx store ~short ~moved));
  (moved = wanted, moved)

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
      | Ok (all_moved, moved) ->
          if moved > 0 then Gc.maybe_spawn ctx store;
          if all_moved then `Ok else `Failed)
