type outcome =
  | Moved
  | Skipped
  | Failed_with of string
  | Refused_by of Guard.reason

type session = {
  ctx : Ctx.t;
  db : Events.db;
  store : Store.t;
  op_id : Ids.t;
  interactive : bool;
  yolo : bool;
  guarded : Store.t list;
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
      actor = Ctx.actor s.ctx;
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
  | Error e -> s.ctx.err (Printf.sprintf "ddf: cannot write event log: %s" e)

let fail s ~item_id ~src ~detail printed =
  s.ctx.err printed;
  record_failure s ~item_id ~src ~detail;
  Failed_with detail

let cannot_discard arg message =
  Printf.sprintf "ddf: cannot discard '%s': %s" arg message

let cross_volume arg =
  cannot_discard arg
    "on a different volume than the graveyard; ddf only moves within a volume"

let refuse s ~item_id ~arg ~src reason =
  let description = Guard.describe reason in
  s.ctx.err (Printf.sprintf "ddf: refusing to discard '%s': %s" arg description);
  s.ctx.err (Printf.sprintf "  ddf -y %s   # discard anyway" arg);
  record_failure s ~item_id ~src:(Some src) ~detail:description;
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
          fail s ~item_id ~src:(Some src) ~detail (cannot_discard arg detail))
  | Error e ->
      (try Unix.rmdir dir with Unix.Unix_error _ -> ());
      let detail = Unix.error_message e in
      let printed =
        if e = Unix.EXDEV then cross_volume arg else cannot_discard arg detail
      in
      fail s ~item_id ~src:(Some src) ~detail printed

let exists_at path =
  match Unix.lstat path with _ -> true | exception Unix.Unix_error _ -> false

let wants_discard s arg =
  (not (s.interactive && s.ctx.stdin_tty))
  || Prompt.confirm s.ctx (Printf.sprintf "discard '%s'?" arg)

let discard_resolved s ~item_id ~arg src =
  if not (exists_at src) then
    if s.yolo then Skipped
    else
      fail s ~item_id ~src:(Some src) ~detail:missing_message
        (cannot_discard arg missing_message)
  else
    let reason =
      if s.yolo then None
      else Guard.check ~home:s.ctx.home ~cwd:s.ctx.cwd ~stores:s.guarded src
    in
    match reason with
    | Some reason -> refuse s ~item_id ~arg ~src reason
    | None -> if wants_discard s arg then move s ~item_id ~arg src else Skipped

let discard_one s arg =
  let item_id = Ids.generate () in
  match Paths.resolve_src ~cwd:s.ctx.cwd arg with
  | Ok src -> discard_resolved s ~item_id ~arg src
  | Error message when s.yolo && message = missing_message -> Skipped
  | Error message ->
      fail s ~item_id ~src:None ~detail:message (cannot_discard arg message)

let count_moved outcomes =
  List.length (List.filter (fun o -> o = Moved) outcomes)

let exit_code outcomes : Ctx.Exit_code.t =
  let any p = List.exists p outcomes in
  if any (function Refused_by _ -> true | _ -> false) then Usage
  else if any (function Failed_with _ -> true | _ -> false) then Failed
  else Ok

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
  Printf.sprintf "discarded %d %s%s (op %s) · undo: ddf undo %s" moved noun
    target short short

let run_in_store (ctx : Ctx.t) store ~interactive ~yolo args db =
  let op_id = Ids.generate () in
  let s =
    {
      ctx;
      db;
      store;
      op_id;
      interactive;
      yolo;
      guarded = store :: Store.readable ctx;
    }
  in
  let outcomes =
    List.rev (List.fold_left (fun acc a -> discard_one s a :: acc) [] args)
  in
  let moved = count_moved outcomes in
  (if moved > 0 then
     let short = Ids.short ~all:(log_ids db) op_id in
     ctx.err (summary ctx store ~short ~moved));
  (outcomes, moved)

let run (ctx : Ctx.t) ~interactive ~yolo args : Ctx.Exit_code.t =
  let store = Store.resolve ctx in
  match Store.ensure store with
  | Error message ->
      ctx.err message;
      Failed
  | Ok () -> (
      match
        Events.with_db store.db (fun db ->
            run_in_store ctx store ~interactive ~yolo args db)
      with
      | Error message ->
          ctx.err (Printf.sprintf "ddf: cannot open event log: %s" message);
          Failed
      | Ok (outcomes, moved) ->
          if moved > 0 then Gc.maybe_spawn ctx store;
          exit_code outcomes)
