type unavailable = Was_restored | Was_expired | Was_purged
type placement = In_place of { created : string list } | Beside of string
type failure = Both_taken of string | System of string

type outcome =
  | Restored of placement
  | Unavailable of unavailable
  | Failed of failure

type batch = {
  op_id : Ids.t;
  argv : string;
  discarded_at : float;
  items : Ledger.item list;
}

type tally = { restored : int; failed : bool }

let make_parents dir =
  let created = ref [] in
  let rec go dir =
    match Unix.stat dir with
    | { st_kind = S_DIR; _ } -> ()
    | _ -> raise (Unix.Unix_error (Unix.ENOTDIR, "mkdir", dir))
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
        go (Filename.dirname dir);
        Unix.mkdir dir 0o755;
        created := dir :: !created
  in
  go dir;
  List.rev !created

let sibling_of (item : Ledger.item) =
  item.src ^ ".restored-" ^ String.sub (Ids.to_string item.item_id) 0 8

let place (item : Ledger.item) =
  match Fs.rename_noreplace item.dest item.src with
  | () -> `In_place
  | exception Unix.Unix_error (Unix.EEXIST, _, _) -> (
      let sibling = sibling_of item in
      match Fs.rename_noreplace item.dest sibling with
      | () -> `Beside sibling
      | exception Unix.Unix_error (Unix.EEXIST, _, _) -> `Both_taken sibling)

let move (item : Ledger.item) =
  try
    let created = make_parents (Filename.dirname item.src) in
    match place item with
    | `In_place -> Restored (In_place { created })
    | `Beside sibling -> Restored (Beside sibling)
    | `Both_taken sibling -> Failed (Both_taken sibling)
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
        (* a concurrent restore moved the item first *)
        Unavailable Was_restored
  with Unix.Unix_error (err, _, _) -> Failed (System (Unix.error_message err))

let detail_of = function
  | In_place { created = [] } -> None
  | In_place { created } -> Some ("created " ^ String.concat ", " created)
  | Beside sibling -> Some ("original path exists, restored as " ^ sibling)

let failure_detail (item : Ledger.item) = function
  | Both_taken sibling ->
      Printf.sprintf "%s exists and so does %s" item.src sibling
  | System msg -> msg

let log (ctx : Ctx.t) ~op_id (item : Ledger.item) kind detail =
  let draft : Events.draft =
    {
      ts = ctx.now ();
      op_id;
      item_id = Some item.item_id;
      kind;
      src = Some item.src;
      dest = Some item.dest;
      actor = Ctx.actor ctx;
      cwd = ctx.cwd;
      argv = Ctx.command_line ctx;
      detail;
    }
  in
  match
    Result.join
      (Events.with_db item.store.db (fun db -> Events.append db draft))
  with
  | Ok () -> ()
  | Error msg ->
      Report.print ctx
        (Report.make "LOG WRITE FAILED"
           Report.
             [
               Text
                 (Printf.sprintf
                    "I could not record a `%s` event for '%s' in the event log \
                     at %s:"
                    (Events.kind_to_string kind)
                    (Paths.display ~cwd:ctx.cwd item.src)
                    item.store.root);
               Indented [ msg ];
             ])

let remove_item_dir (item : Ledger.item) =
  try Unix.rmdir (Filename.dirname item.dest) with Unix.Unix_error _ -> ()

let restore_item ctx ~op_id (item : Ledger.item) =
  match item.status with
  | Restored -> Unavailable Was_restored
  | Expired -> Unavailable Was_expired
  | Purged -> Unavailable Was_purged
  | Restorable ->
      let outcome = move item in
      (match outcome with
      | Restored placement ->
          log ctx ~op_id item Events.Restored (detail_of placement);
          remove_item_dir item
      | Failed failure ->
          log ctx ~op_id item Events.Restore_failed
            (Some (failure_detail item failure))
      | Unavailable _ -> ());
      outcome

let show (ctx : Ctx.t) path = Paths.display ~cwd:ctx.cwd path

let unavailable_text path = function
  | Was_restored -> Printf.sprintf "'%s' was already restored." path
  | Was_expired ->
      Printf.sprintf
        "'%s' is no longer in the graveyard, so there is nothing to restore."
        path
  | Was_purged ->
      Printf.sprintf "'%s' was purged, so there is nothing to restore." path

let failure_report ctx (item : Ledger.item) failure =
  let path = show ctx item.src in
  let body : Report.block list =
    match failure with
    | Both_taken sibling ->
        [
          Text
            (Printf.sprintf
               "'%s' and '%s' both exist, so I have nowhere to put it back."
               path (show ctx sibling));
          Text "Hint: Move one of them aside and run the command again.";
        ]
    | System msg ->
        [
          Text
            (Printf.sprintf "I could not move '%s' out of the graveyard:" path);
          Indented [ msg ];
        ]
  in
  Report.make "CANNOT RESTORE" body

let report_outcome (ctx : Ctx.t) (item : Ledger.item) = function
  | Restored (In_place { created = [] }) ->
      ctx.err (Printf.sprintf "restored %s" (show ctx item.src))
  | Restored (In_place { created }) ->
      ctx.err
        (Printf.sprintf "restored %s (created %s)" (show ctx item.src)
           (String.concat ", " (List.map (show ctx) created)))
  | Restored (Beside sibling) ->
      ctx.err
        (Printf.sprintf "restored %s → %s (original path exists)"
           (show ctx item.src) (show ctx sibling))
  | Unavailable why ->
      let path = show ctx item.src in
      Report.print ctx
        (Report.make "CANNOT RESTORE" [ Text (unavailable_text path why) ])
  | Failed failure -> Report.print ctx (failure_report ctx item failure)

let restore_batch (ctx : Ctx.t) ~op_id batch =
  List.fold_left
    (fun tally item ->
      let outcome = restore_item ctx ~op_id item in
      report_outcome ctx item outcome;
      match outcome with
      | Restored _ -> { tally with restored = tally.restored + 1 }
      | Unavailable _ | Failed _ -> { tally with failed = true })
    { restored = 0; failed = false }
    batch.items

let restorable_or_all (items : Ledger.item list) =
  match List.filter (fun (i : Ledger.item) -> i.status = Restorable) items with
  | [] -> items
  | live -> live

let batch_of_target : Ledger.target -> batch = function
  | Op op ->
      {
        op_id = op.op_id;
        argv = op.argv;
        discarded_at = op.discarded_at;
        items = restorable_or_all op.items;
      }
  | Item item ->
      {
        op_id = item.op_id;
        argv = item.argv;
        discarded_at = item.discarded_at;
        items = [ item ];
      }

let load (ctx : Ctx.t) = Ledger.load ctx (Store.readable ctx)

let shorten items =
  let all =
    List.concat_map (fun (i : Ledger.item) -> [ i.op_id; i.item_id ]) items
  in
  fun id -> Ids.short ~all id

let describe_candidate ctx short : Ledger.target -> string = function
  | Op op -> Printf.sprintf "%s  op (%s)" (short op.op_id) op.argv
  | Item item ->
      Printf.sprintf "%s  %s" (short item.item_id) (show ctx item.src)

let resolve (ctx : Ctx.t) items arg =
  match Ledger.resolve_target ~cwd:ctx.cwd items arg with
  | Ids.Unique target -> Some (batch_of_target target)
  | Ids.Ambiguous candidates ->
      let short = shorten items in
      Report.print ctx
        (Report.ambiguous arg
           (List.map (describe_candidate ctx short) candidates));
      None
  | Ids.Missing ->
      Report.print ctx (Report.no_match arg);
      None

let exit_of failed : Ctx.Exit_code.t = if failed then Failed else Ok

let summary (ctx : Ctx.t) short batch tally =
  if tally.restored > 0 then
    ctx.err
      (Printf.sprintf "restored %d %s from op %s (%s, %s)" tally.restored
         (if tally.restored = 1 then "item" else "items")
         (short batch.op_id) batch.argv
         (Render.ago ~now:(ctx.now ()) batch.discarded_at))

let nothing_to_undo (ctx : Ctx.t) ~anywhere =
  ctx.err
    (if anywhere then "nothing to undo"
     else Printf.sprintf "nothing to undo under %s (try --anywhere)" ctx.cwd)

let undo (ctx : Ctx.t) ~anywhere target : Ctx.Exit_code.t =
  let items = load ctx in
  let short = shorten items in
  let op_id = Ids.generate () in
  let batch =
    match target with
    | Some arg -> resolve ctx items arg
    | None -> (
        match Ledger.next_undo ~cwd:ctx.cwd ~anywhere items with
        | Some op -> Some (batch_of_target (Op op))
        | None ->
            nothing_to_undo ctx ~anywhere;
            None)
  in
  match batch with
  | None -> Failed
  | Some batch ->
      let tally = restore_batch ctx ~op_id batch in
      summary ctx short batch tally;
      exit_of tally.failed

let restore (ctx : Ctx.t) targets : Ctx.Exit_code.t =
  let items = load ctx in
  let op_id = Ids.generate () in
  let failed =
    List.fold_left
      (fun failed arg ->
        match resolve ctx items arg with
        | None -> true
        | Some batch -> (restore_batch ctx ~op_id batch).failed || failed)
      false targets
  in
  exit_of failed
