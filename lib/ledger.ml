open! Import

type status = Restorable | Restored | Expired | Purged

type item = {
  item_id : Ids.t;
  op_id : Ids.t;
  src : string;
  dest : string;
  discarded_at : float;
  argv : string;
  status : status;
}

type op = {
  op_id : Ids.t;
  argv : string;
  discarded_at : float;
  items : item list;
}

type target = Op of op | Item of item

let is_restorable (item : item) =
  match item.status with
  | Restorable -> true
  | Restored | Expired | Purged -> false

let status_of_kind : Events.kind -> status option = function
  | Discarded | Restore_failed -> Some Restorable
  | Restored -> Some Restored
  | Purged -> Some Purged
  | Observed_expired -> Some Expired
  | Discard_failed | Gc_ran -> None

type discard = { seq : int; event : Events.draft; src : string; dest : string }

(* What the log says about one item so far. [latest] is the newest event that
   sets a status; an item exists only once a [Discarded] event names it. *)
type entry = { first_discard : discard option; latest : int * status }

let note entries (e : Events.t) =
  match (e.event.item_id, status_of_kind e.event.kind) with
  | None, _ | _, None -> ()
  | Some id, Some status ->
      let previous = Ids.Table.find_opt entries id in
      let latest =
        match previous with
        | Some { latest = (seq, _) as kept; _ } when seq > e.seq -> kept
        | _ -> (e.seq, status)
      in
      let discard =
        match e.event with
        | { kind = Discarded; src = Some src; dest = Some dest; _ } ->
            Some { seq = e.seq; event = e.event; src; dest }
        | _ -> None
      in
      let first_discard =
        match (Option.bind previous (fun p -> p.first_discard), discard) with
        | Some kept, Some d when kept.seq < d.seq -> Some kept
        | kept, None -> kept
        | _, d -> d
      in
      Ids.Table.replace entries id { first_discard; latest }

(* Items newest first, each with the [seq] of its latest status event. *)
let project_with_latest events =
  let entries = Ids.Table.create 64 in
  List.iter (note entries) events;
  Ids.Table.fold
    (fun item_id entry acc ->
      match entry with
      | { first_discard = None; _ } -> acc
      | { first_discard = Some d; latest = latest_seq, status } ->
          ( d.seq,
            ( {
                item_id;
                op_id = d.event.op_id;
                src = d.src;
                dest = d.dest;
                discarded_at = d.event.ts;
                argv = d.event.argv;
                status;
              },
              latest_seq ) )
          :: acc)
    entries []
  |> List.sort (fun (seq_a, ((a : item), _)) (seq_b, ((b : item), _)) ->
         match Float.compare b.discarded_at a.discarded_at with
         | 0 -> Int.compare seq_b seq_a
         | c -> c)
  |> List.map snd

let project events = List.map fst (project_with_latest events)

let dest_missing dest =
  match Unix.lstat dest with
  | _ -> false
  | exception Unix.Unix_error ((ENOENT | ENOTDIR), _, _) -> true
  | exception Unix.Unix_error _ -> false

let expiry_event (ctx : Ctx.t) (item : item) : Events.draft =
  {
    ts = ctx.now ();
    op_id = item.op_id;
    item_id = Some item.item_id;
    kind = Observed_expired;
    src = Some item.src;
    dest = Some item.dest;
    cwd = ctx.cwd;
    argv = Ctx.command_line ctx;
    detail = None;
  }

(* Another process may restore or purge the item between the read and this
   write, so the note lands only if no newer event for the item exists. *)
let check_restorable ctx (store : Store.t) db ((item : item), latest_seq) =
  if is_restorable item && dest_missing item.dest then (
    (match Events.append_if_latest db ~latest_seq (expiry_event ctx item) with
    | Ok (`Appended | `Superseded) -> ()
    | Error msg ->
        Report.print ctx
          (Report.make "LOG WRITE FAILED"
             Report.
               [
                 Text
                   (Printf.sprintf
                      "I noticed an expired item but could not record it in \
                       the event log at %s:"
                      store.root);
                 Indented [ msg ];
               ]));
    { item with status = Expired })
  else item

type view = item list
type scope = Under of string | Everywhere

let load (ctx : Ctx.t) (store : Store.t) : view =
  if not (Sys.file_exists store.db) then []
  else
    let read db =
      Events.all db
      |> Result.map (fun events ->
             project_with_latest events
             |> List.map (check_restorable ctx store db))
    in
    let note msg =
      Report.print ctx
        (Report.make "UNREADABLE STORE"
           Report.
             [
               Text
                 (Printf.sprintf
                    "I skipped the store at %s because I could not read its \
                     event log:"
                    store.root);
               Indented [ msg ];
             ]);
      []
    in
    match Result.join (Events.with_db store.db read) with
    | Ok items -> items
    | Error msg -> note msg

let dedupe items =
  let seen = Ids.Table.create 16 in
  List.filter
    (fun (item : item) ->
      let fresh = not (Ids.Table.mem seen item.item_id) in
      Ids.Table.replace seen item.item_id ();
      fresh)
    items

let group_by_op items =
  let groups = Ids.Table.create 16 in
  let order =
    List.fold_left
      (fun order (item : item) ->
        match Ids.Table.find_opt groups item.op_id with
        | Some (first, rest) ->
            Ids.Table.replace groups item.op_id (first, item :: rest);
            order
        | None ->
            Ids.Table.replace groups item.op_id (item, []);
            item.op_id :: order)
      [] items
  in
  List.rev order
  |> List.filter_map (fun op_id ->
         Ids.Table.find_opt groups op_id
         |> Option.map (fun ((first : item), rest) ->
                let items = first :: List.rev rest in
                {
                  op_id;
                  argv = first.argv;
                  discarded_at =
                    List.fold_left
                      (fun acc (i : item) -> Float.min acc i.discarded_at)
                      first.discarded_at items;
                  items;
                }))

let ops items =
  group_by_op items
  |> List.map (fun op -> { op with items = List.rev op.items })
  |> List.stable_sort (fun (a : op) (b : op) ->
         Float.compare b.discarded_at a.discarded_at)

let of_events events : view = project events

let in_scope scope (item : item) =
  match scope with
  | Everywhere -> true
  | Under dir -> Paths.is_under ~root:dir item.src

let restorable scope view =
  List.filter (fun i -> is_restorable i && in_scope scope i) view

let find view id = List.find_opt (fun (i : item) -> Ids.equal i.item_id id) view

let short view =
  let all = List.concat_map (fun (i : item) -> [ i.op_id; i.item_id ]) view in
  fun id -> Ids.short ~all id

let target_id = function Op o -> o.op_id | Item i -> i.item_id

let resolve_path ~cwd items arg =
  let src = Paths.resolve_lenient ~cwd arg in
  let newer best (i : item) =
    match best with
    | Some (b : item) when Float.O.(b.discarded_at >= i.discarded_at) -> best
    | _ -> Some i
  in
  items
  |> List.filter (fun (i : item) -> is_restorable i && String.equal i.src src)
  |> List.fold_left newer None
  |> Option.fold ~none:Ids.Missing ~some:(fun i -> Ids.Unique (Item i))

let resolve_target ~cwd items arg =
  let candidates =
    List.map (fun o -> Op o) (ops items) @ List.map (fun i -> Item i) items
  in
  match Ids.find_prefix target_id candidates arg with
  | Ids.Missing -> resolve_path ~cwd items arg
  | found -> found

let next_undo scope view =
  List.find_map
    (fun (o : op) ->
      if List.exists (fun i -> is_restorable i && in_scope scope i) o.items then
        Some { o with items = List.filter is_restorable o.items }
      else None)
    (ops view)
