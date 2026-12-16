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

let status_of_kind : Events.kind -> status option = function
  | Discarded | Restore_failed -> Some Restorable
  | Restored -> Some Restored
  | Purged -> Some Purged
  | Observed_expired -> Some Expired
  | Discard_failed | Gc_ran -> None

let project events =
  let discards = Hashtbl.create 64 and latest = Hashtbl.create 64 in
  let newer seq = function None -> true | Some (prev, _) -> seq > prev in
  let note (e : Events.t) =
    match (e.event.item_id, status_of_kind e.event.kind) with
    | None, _ | _, None -> ()
    | Some id, Some status -> (
        if newer e.seq (Hashtbl.find_opt latest id) then
          Hashtbl.replace latest id (e.seq, status);
        match (e.event, Hashtbl.find_opt discards id) with
        | { kind = Discarded; src = Some _; dest = Some _; _ }, None ->
            Hashtbl.replace discards id e
        | { kind = Discarded; src = Some _; dest = Some _; _ }, Some prev
          when e.seq < prev.seq ->
            Hashtbl.replace discards id e
        | _ -> ())
  in
  List.iter note events;
  Hashtbl.fold
    (fun item_id (d : Events.t) acc ->
      let src = Option.get d.event.src and dest = Option.get d.event.dest in
      let _, status = Hashtbl.find latest item_id in
      ( d.seq,
        {
          item_id;
          op_id = d.event.op_id;
          src;
          dest;
          discarded_at = d.event.ts;
          argv = d.event.argv;
          status;
        } )
      :: acc)
    discards []
  |> List.sort (fun (seq_a, (a : item)) (seq_b, (b : item)) ->
         match Float.compare b.discarded_at a.discarded_at with
         | 0 -> Int.compare seq_b seq_a
         | c -> c)
  |> List.map snd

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

let check_restorable ctx (store : Store.t) db (item : item) =
  if item.status = Restorable && dest_missing item.dest then (
    (match Events.append db (expiry_event ctx item) with
    | Ok () -> ()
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
      Events.all db |> project |> List.map (check_restorable ctx store db)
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
    match Events.with_db store.db read with
    | Ok items -> items
    | Error msg -> note msg
    | exception (Failure msg | Sqlite3.Error msg) -> note msg

let ops items =
  let order = ref [] and groups = Hashtbl.create 16 in
  List.iter
    (fun (item : item) ->
      let key = item.op_id in
      match Hashtbl.find_opt groups key with
      | Some members -> Hashtbl.replace groups key (item :: members)
      | None ->
          order := key :: !order;
          Hashtbl.replace groups key [ item ])
    items;
  List.rev !order
  |> List.map (fun key ->
         let items = Hashtbl.find groups key in
         let first = List.hd items in
         let discarded_at =
           List.fold_left
             (fun acc (i : item) -> Float.min acc i.discarded_at)
             first.discarded_at items
         in
         { op_id = first.op_id; argv = first.argv; discarded_at; items })
  |> List.stable_sort (fun (a : op) (b : op) ->
         Float.compare b.discarded_at a.discarded_at)

let of_events events : view = project events

let in_scope scope (item : item) =
  match scope with
  | Everywhere -> true
  | Under dir -> Paths.is_under ~root:dir item.src

let restorable scope view =
  List.filter (fun (i : item) -> i.status = Restorable && in_scope scope i) view

let find view id = List.find_opt (fun (i : item) -> i.item_id = id) view

let short view =
  let all = List.concat_map (fun (i : item) -> [ i.op_id; i.item_id ]) view in
  fun id -> Ids.short ~all id

let target_id = function Op o -> o.op_id | Item i -> i.item_id

let resolve_path ~cwd items arg =
  let src = Paths.resolve_lenient ~cwd arg in
  let newer best (i : item) =
    match best with
    | Some (b : item) when b.discarded_at >= i.discarded_at -> best
    | _ -> Some i
  in
  items
  |> List.filter (fun (i : item) -> i.status = Restorable && i.src = src)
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
  let live (i : item) = i.status = Restorable in
  List.find_map
    (fun (o : op) ->
      if List.exists (fun i -> live i && in_scope scope i) o.items then
        Some { o with items = List.filter live o.items }
      else None)
    (ops view)
