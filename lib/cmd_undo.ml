open! Import

type unavailable = Was_restored | Was_expired | Was_purged
type placement = In_place of { created : Paths.t list } | Beside of Paths.t
type failure = Both_taken of Paths.t | System of string

type outcome =
  | Restored of placement
  | Unavailable of unavailable
  | Failed of failure

type tally = { restored : int; failed : bool }

let make_parents dir =
  let created = ref [] in
  let rec go dir =
    let path = Paths.to_string dir in
    match Unix.stat path with
    | { st_kind = S_DIR; _ } -> ()
    | _ -> raise (Unix.Unix_error (Unix.ENOTDIR, "mkdir", path))
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
        go (Paths.parent dir);
        Unix.mkdir path 0o755;
        created := dir :: !created
  in
  go dir;
  List.rev !created

let sibling_of (item : Ledger.item) =
  Paths.with_suffix item.src
    (".restored-" ^ String.sub (Ids.to_string item.item_id) 0 8)

let place (item : Ledger.item) ~created =
  let dest = Paths.to_string item.dest in
  match Fs.rename_noreplace dest (Paths.to_string item.src) with
  | () -> Restored (In_place { created })
  | exception Unix.Unix_error (Unix.EEXIST, _, _) -> (
      let sibling = sibling_of item in
      match Fs.rename_noreplace dest (Paths.to_string sibling) with
      | () -> Restored (Beside sibling)
      | exception Unix.Unix_error (Unix.EEXIST, _, _) ->
          Failed (Both_taken sibling))

let move (item : Ledger.item) =
  try
    let created = make_parents (Paths.parent item.src) in
    match place item ~created with
    | outcome -> outcome
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Unavailable Was_restored
  with Unix.Unix_error (err, _, _) -> Failed (System (Unix.error_message err))

let detail_of = function
  | In_place { created = [] } -> None
  | In_place { created } ->
      Some ("created " ^ String.concat ", " (List.map Paths.to_string created))
  | Beside sibling ->
      Some ("original path exists, restored as " ^ Paths.to_string sibling)

let failure_detail (item : Ledger.item) = function
  | Both_taken sibling ->
      Printf.sprintf "%s exists and so does %s" (Paths.to_string item.src)
        (Paths.to_string sibling)
  | System msg -> msg

let log (ctx : Ctx.t) (store : Store.t) db (item : Ledger.item) kind detail =
  let draft =
    Events.make ctx ~item_id:item.item_id ~src:(Paths.to_string item.src)
      ~dest:(Paths.to_string item.dest)
      ?detail kind
  in
  match Events.append db draft with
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
                    (Paths.to_string store.root));
               Indented [ msg ];
             ])

let remove_item_dir (item : Ledger.item) =
  try Unix.rmdir (Paths.to_string (Paths.parent item.dest))
  with Unix.Unix_error _ -> ()

let restore_item ctx store db (item : Ledger.item) =
  match item.status with
  | Restored -> Unavailable Was_restored
  | Expired -> Unavailable Was_expired
  | Purged -> Unavailable Was_purged
  | Restorable ->
      let outcome = move item in
      (match outcome with
      | Restored placement ->
          log ctx store db item Events.Restored (detail_of placement);
          remove_item_dir item
      | Failed failure ->
          log ctx store db item Events.Restore_failed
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

(* Parents before children. An op written before batches were collapsed can
   hold a directory and a path inside it; restoring the inner path first would
   create its parents, and the directory would come back beside them. *)
let parents_first items =
  let depth (item : Ledger.item) =
    String.fold_left
      (fun n c -> if Char.equal c '/' then n + 1 else n)
      0 (Paths.to_string item.src)
  in
  List.stable_sort (fun a b -> Int.compare (depth a) (depth b)) items

let restore_op (ctx : Ctx.t) store db (op : Ledger.op) =
  List.fold_left
    (fun tally item ->
      let outcome = restore_item ctx store db item in
      report_outcome ctx item outcome;
      match outcome with
      | Restored _ -> { tally with restored = tally.restored + 1 }
      | Unavailable _ | Failed _ -> { tally with failed = true })
    { restored = 0; failed = false }
    (parents_first op.items)

let restorable_or_all (items : Ledger.item list) =
  match List.filter Ledger.is_restorable items with [] -> items | live -> live

let items_of_target : Ledger.target -> Ledger.item list = function
  | Op op -> restorable_or_all op.items
  | Item item -> [ item ]

let describe_candidate ctx short : Ledger.target -> string = function
  | Op op -> Printf.sprintf "%s  op (%s)" (short op.op_id) op.argv
  | Item item ->
      Printf.sprintf "%s  %s" (short item.item_id) (show ctx item.src)

let resolve (ctx : Ctx.t) view arg =
  match Ledger.resolve_target ~cwd:ctx.cwd view arg with
  | Ids.Unique target -> Some (items_of_target target)
  | Ids.Ambiguous candidates ->
      let short = Ledger.short view in
      Report.print ctx
        (Report.ambiguous arg
           (List.map (describe_candidate ctx short) candidates));
      None
  | Ids.Missing ->
      Report.print ctx (Report.no_match arg);
      None

let selected_ops (ctx : Ctx.t) view targets =
  match targets with
  | [] -> (
      match Ledger.next_undo Everywhere view with
      | Some op -> ([ op ], false)
      | None ->
          ctx.err "nothing to undo";
          ([], false))
  | _ ->
      let picked = List.map (resolve ctx view) targets in
      ( Ledger.group_by_op
          (Ledger.dedupe (List.concat_map (Option.value ~default:[]) picked)),
        List.exists Option.is_none picked )

let summary (ctx : Ctx.t) short (op : Ledger.op) tally =
  if tally.restored > 0 then
    ctx.err
      (Printf.sprintf "restored %d %s from op %s (%s, %s)" tally.restored
         (if tally.restored = 1 then "item" else "items")
         (short op.op_id) op.argv
         (Render.ago ~now:(ctx.now ()) op.discarded_at))

let cannot_open_log (store : Store.t) message =
  Report.make "CANNOT OPEN LOG"
    Report.
      [
        Text
          (Printf.sprintf
             "I could not open the event log at %s, so I left everything in \
              the graveyard:"
             store.db);
        Indented [ message ];
      ]

let run (ctx : Ctx.t) targets : Ctx.Exit_code.outcome =
  let store = Store.resolve ctx in
  let view = Ledger.load ctx store in
  let short = Ledger.short view in
  let ops, unresolved = selected_ops ctx view targets in
  let restore_all db =
    List.fold_left
      (fun failed op ->
        let tally = restore_op ctx store db op in
        summary ctx short op tally;
        tally.failed || failed)
      unresolved ops
  in
  let failed =
    match ops with
    | [] -> unresolved
    | _ :: _ -> (
        match Events.with_db store.db restore_all with
        | Ok failed -> failed
        | Error message ->
            Report.print ctx (cannot_open_log store message);
            true)
  in
  if failed then `Failed else `Ok
