open! Import

type kind =
  | Discarded
  | Discard_failed
  | Restored
  | Restore_failed
  | Purged
  | Observed_expired
  | Gc_ran

let kind_to_string = function
  | Discarded -> "discarded"
  | Discard_failed -> "discard_failed"
  | Restored -> "restored"
  | Restore_failed -> "restore_failed"
  | Purged -> "purged"
  | Observed_expired -> "observed_expired"
  | Gc_ran -> "gc_ran"

let all_kinds =
  [
    Discarded;
    Discard_failed;
    Restored;
    Restore_failed;
    Purged;
    Observed_expired;
    Gc_ran;
  ]

let kind_of_string s =
  List.find_opt (fun k -> String.equal (kind_to_string k) s) all_kinds

type draft = {
  ts : float;
  op_id : Ids.t;
  item_id : Ids.t option;
  kind : kind;
  src : string option;
  dest : string option;
  cwd : string;
  argv : string;
  detail : string option;
}

let make (ctx : Ctx.t) ?item_id ?src ?dest ?detail kind =
  {
    ts = ctx.now ();
    op_id = ctx.op_id;
    item_id;
    kind;
    src;
    dest;
    cwd = Paths.to_string ctx.cwd;
    argv = Ctx.command_line ctx;
    detail;
  }

type t = { seq : int; event : draft }
type db = Sqlite3.db

let ops_table =
  {|CREATE TABLE ops (
  op_id TEXT NOT NULL PRIMARY KEY,
  cwd   TEXT NOT NULL,
  argv  TEXT NOT NULL
)|}

let events_table name =
  Printf.sprintf
    {|CREATE TABLE %s (
  seq     INTEGER PRIMARY KEY,
  ts      REAL    NOT NULL,
  op_id   TEXT    NOT NULL,
  item_id TEXT,
  kind    TEXT    NOT NULL,
  src     TEXT,
  dest    TEXT,
  detail  TEXT
)|}
    name

let events_index = "CREATE INDEX events_item_id ON events (item_id)"

let schema =
  String.concat ";\n" [ ops_table; events_table "events"; events_index ]

(* Version 1 kept cwd and argv on every event. Copy each op's first values into
   ops, then rebuild events without those columns: SQLite cannot drop a NOT NULL
   column in place. Seqs are copied as they are. *)
let migrate_v1 =
  String.concat ";\n"
    [
      ops_table;
      "INSERT OR IGNORE INTO ops (op_id, cwd, argv) SELECT op_id, cwd, argv \
       FROM events ORDER BY seq";
      events_table "events_v2";
      "INSERT INTO events_v2 SELECT seq, ts, op_id, item_id, kind, src, dest, \
       detail FROM events";
      "DROP TABLE events";
      "ALTER TABLE events_v2 RENAME TO events";
      events_index;
    ]

let busy_timeout_ms = 5000

exception Busy of string

let check db rc =
  let msg () = Sqlite3.Rc.to_string rc ^ ": " ^ Sqlite3.errmsg db in
  match rc with
  | Sqlite3.Rc.OK -> ()
  | BUSY | LOCKED -> raise (Busy (msg ()))
  | _ -> failwith (msg ())

let exec_ok db sql = check db (Sqlite3.exec db sql)
let close db = ignore (Sqlite3.db_close db)
let schema_version = 2

let user_version db =
  let current = ref 0 in
  check db
    (Sqlite3.exec db
       ~cb:(fun row _ ->
         Option.iter (fun v -> current := int_of_string v) row.(0))
       "PRAGMA user_version");
  !current

let refuse_newer_schema db =
  let found = user_version db in
  if found > schema_version then
    failwith
      (Printf.sprintf
         "the event log has schema version %d, but this ddf reads only up to \
          version %d. Upgrade ddf."
         found schema_version)

let has_table db name =
  let found = ref false in
  check db
    (Sqlite3.exec db
       ~cb:(fun _ _ -> found := true)
       (Printf.sprintf
          "SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = '%s'"
          name));
  !found

(* Runs under BEGIN IMMEDIATE, so of several processes opening one old log, the
   first migrates it and the others find it current. The table layout decides
   the step, not only user_version, so a v1 log whose version was never set
   still migrates. *)
let upgrade db =
  refuse_newer_schema db;
  if user_version db < schema_version then (
    (match (has_table db "events", has_table db "ops") with
    | false, _ -> exec_ok db schema
    | true, false -> exec_ok db migrate_v1
    | true, true -> ());
    exec_ok db (Printf.sprintf "PRAGMA user_version = %d" schema_version))

(* Statement errors for the migration, keeping BUSY apart so that
   configure_retrying can retry it. *)
let exec_classified db sql =
  match Sqlite3.exec db sql with
  | Sqlite3.Rc.OK -> Ok ()
  | (BUSY | LOCKED) as rc ->
      Error (`Busy (Sqlite3.Rc.to_string rc ^ ": " ^ Sqlite3.errmsg db))
  | rc -> Error (`Failed (Sqlite3.Rc.to_string rc ^ ": " ^ Sqlite3.errmsg db))
  | exception Sqlite3.Error msg -> Error (`Failed msg)

let classify f =
  match f () with
  | () -> Ok ()
  | exception Busy msg -> Error (`Busy msg)
  | exception Failure msg -> Error (`Failed msg)
  | exception Sqlite3.Error msg -> Error (`Failed msg)

let upgrade_in_transaction db =
  match
    Txn.immediate (exec_classified db) (fun () ->
        classify (fun () -> upgrade db))
  with
  | Ok () -> ()
  | Error (`Busy msg) -> raise (Busy msg)
  | Error (`Failed msg) -> failwith msg

let configure db =
  Sqlite3.busy_timeout db busy_timeout_ms;
  refuse_newer_schema db;
  exec_ok db "PRAGMA journal_mode=WAL";
  if user_version db < schema_version then upgrade_in_transaction db

(* Two processes setting up a fresh file at once can fail with BUSY even with
   busy_timeout set, so setup retries until the deadline. *)
let rec configure_retrying ~deadline db =
  try configure db
  with Busy _ when Float.O.(Unix.gettimeofday () < deadline) ->
    Unix.sleepf 0.005;
    configure_retrying ~deadline db

let open_db path =
  match Sqlite3.db_open path with
  | exception Sqlite3.Error msg -> Error msg
  | db -> (
      let deadline =
        Unix.gettimeofday () +. (float_of_int busy_timeout_ms /. 1000.)
      in
      try
        configure_retrying ~deadline db;
        Ok db
      with Busy msg | Failure msg | Sqlite3.Error msg ->
        close db;
        Error msg)

let with_db path f =
  match open_db path with
  | Error _ as e -> e
  | Ok db -> Fun.protect ~finally:(fun () -> close db) (fun () -> Ok (f db))

let with_stmt db sql f =
  let stmt = Sqlite3.prepare db sql in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.finalize stmt))
    (fun () -> f stmt)

let text = function Some s -> Sqlite3.Data.TEXT s | None -> Sqlite3.Data.NULL
let columns = "ts, op_id, item_id, kind, src, dest, detail"

let values d =
  Sqlite3.Data.
    [
      FLOAT d.ts;
      TEXT (Ids.to_string d.op_id);
      text (Option.map Ids.to_string d.item_id);
      TEXT (kind_to_string d.kind);
      text d.src;
      text d.dest;
      text d.detail;
    ]

let run_insert db sql values =
  try
    with_stmt db sql (fun stmt ->
        let error rc =
          Error (Sqlite3.Rc.to_string rc ^ ": " ^ Sqlite3.errmsg db)
        in
        match Sqlite3.bind_values stmt values with
        | Sqlite3.Rc.OK -> (
            match Sqlite3.step stmt with
            | Sqlite3.Rc.DONE -> Ok (Sqlite3.changes db)
            | rc -> error rc)
        | rc -> error rc)
  with Sqlite3.Error msg -> Error msg

(* The op's first event writes its ops row; later events of the op find it
   there. A savepoint makes the two inserts one commit, inside or outside an
   enclosing transaction. *)
let with_op db d insert_event =
  let exec sql =
    match Sqlite3.exec db sql with
    | Sqlite3.Rc.OK -> Ok ()
    | rc -> Error (Sqlite3.Rc.to_string rc ^ ": " ^ Sqlite3.errmsg db)
    | exception Sqlite3.Error msg -> Error msg
  in
  Txn.savepoint exec "append" (fun () ->
      Result.bind
        (run_insert db
           "INSERT OR IGNORE INTO ops (op_id, cwd, argv) VALUES (?, ?, ?)"
           Sqlite3.Data.
             [ TEXT (Ids.to_string d.op_id); TEXT d.cwd; TEXT d.argv ])
        (fun _ -> insert_event ()))

let append db d =
  with_op db d (fun () ->
      run_insert db
        (Printf.sprintf "INSERT INTO events (%s) VALUES (?, ?, ?, ?, ?, ?, ?)"
           columns)
        (values d))
  |> Result.map ignore

let append_if_latest db ~item_id ~latest_seq d =
  let d = { d with item_id = Some item_id } in
  with_op db d (fun () ->
      run_insert db
        (Printf.sprintf
           "INSERT INTO events (%s) SELECT ?, ?, ?, ?, ?, ?, ? WHERE (SELECT \
            MAX(seq) FROM events WHERE item_id = ?) = ?"
           columns)
        (values d
        @ Sqlite3.Data.
            [ TEXT (Ids.to_string item_id); INT (Int64.of_int latest_seq) ]))
  |> Result.map (function 0 -> `Superseded | _ -> `Appended)

let column_text stmt i =
  match Sqlite3.column stmt i with Sqlite3.Data.TEXT s -> Some s | _ -> None

(* An event row before its op's cwd and argv are attached. *)
type row = { seq : int; event : Ids.t -> string -> string -> draft }

let row_to_event stmt =
  let ( let* ) = Option.bind in
  let* op_id = Option.bind (column_text stmt 2) Ids.of_string in
  let* kind = Option.bind (column_text stmt 4) kind_of_string in
  let seq = Sqlite3.column_int stmt 0 in
  let ts = Sqlite3.column_double stmt 1 in
  let item_id = Option.bind (column_text stmt 3) Ids.of_string in
  let src = column_text stmt 5 in
  let dest = column_text stmt 6 in
  let detail = column_text stmt 7 in
  Some
    ( op_id,
      {
        seq;
        event =
          (fun op_id cwd argv ->
            { ts; op_id; item_id; kind; src; dest; cwd; argv; detail });
      } )

let rc_error db rc = Error (Sqlite3.Rc.to_string rc ^ ": " ^ Sqlite3.errmsg db)

let select db sql ~bind ~row =
  try
    with_stmt db sql (fun stmt ->
        match bind stmt with
        | Sqlite3.Rc.OK ->
            let rec loop acc =
              match Sqlite3.step stmt with
              | Sqlite3.Rc.ROW ->
                  loop
                    (Option.fold ~none:acc ~some:(fun x -> x :: acc) (row stmt))
              | Sqlite3.Rc.DONE -> Ok (List.rev acc)
              | rc -> rc_error db rc
            in
            loop []
        | rc -> rc_error db rc)
  with Sqlite3.Error msg -> Error msg

let op_row stmt =
  let ( let* ) = Option.bind in
  let* op_id = Option.bind (column_text stmt 0) Ids.of_string in
  let* cwd = column_text stmt 1 in
  let* argv = column_text stmt 2 in
  Some (op_id, (cwd, argv))

(* Events first, then ops: an op's row is written no later than its first
   event and never removed, so every event read here finds its op. Each op's
   cwd and argv are read once and shared by all its events. An event whose op
   row is missing is skipped, as a row this ddf cannot parse is. *)
let all db =
  let ( let* ) = Result.bind in
  let* rows =
    select db
      "SELECT seq, ts, op_id, item_id, kind, src, dest, detail FROM events \
       ORDER BY seq"
      ~bind:(fun _ -> Sqlite3.Rc.OK)
      ~row:row_to_event
  in
  let* ops =
    select db "SELECT op_id, cwd, argv FROM ops"
      ~bind:(fun _ -> Sqlite3.Rc.OK)
      ~row:op_row
  in
  let table = Ids.Table.create (List.length ops) in
  List.iter (fun (op_id, op) -> Ids.Table.replace table op_id op) ops;
  Ok
    (List.filter_map
       (fun (op_id, (r : row)) ->
         Ids.Table.find_opt table op_id
         |> Option.map (fun (cwd, argv) ->
             ({ seq = r.seq; event = r.event op_id cwd argv } : t)))
       rows)

let last_gc db =
  select db "SELECT ts FROM events WHERE kind = ? ORDER BY seq DESC LIMIT 1"
    ~bind:(fun stmt -> Sqlite3.bind_text stmt 1 (kind_to_string Gc_ran))
    ~row:(fun stmt -> Some (Sqlite3.column_double stmt 0))
  |> Result.map (function [] -> None | ts :: _ -> Some ts)

let read path = Result.join (with_db path all)
