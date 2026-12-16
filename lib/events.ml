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

let make (ctx : Ctx.t) ~op_id ?item_id ?src ?dest ?detail kind =
  {
    ts = ctx.now ();
    op_id;
    item_id;
    kind;
    src;
    dest;
    cwd = ctx.cwd;
    argv = Ctx.command_line ctx;
    detail;
  }

type t = { seq : int; event : draft }
type db = Sqlite3.db

let schema =
  {|CREATE TABLE IF NOT EXISTS events (
  seq     INTEGER PRIMARY KEY,
  ts      REAL    NOT NULL,
  op_id   TEXT    NOT NULL,
  item_id TEXT,
  kind    TEXT    NOT NULL,
  src     TEXT,
  dest    TEXT,
  cwd     TEXT    NOT NULL,
  argv    TEXT    NOT NULL,
  detail  TEXT
);
CREATE INDEX IF NOT EXISTS events_item_id ON events (item_id)|}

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
let schema_version = 1

let user_version db =
  let current = ref 0 in
  check db
    (Sqlite3.exec db
       ~cb:(fun row _ ->
         Option.iter (fun v -> current := int_of_string v) row.(0))
       "PRAGMA user_version");
  !current

(* A log written by a newer ddf may hold events this one cannot read, so it is
   refused before anything writes to it. *)
let refuse_newer_schema db =
  let found = user_version db in
  if found > schema_version then
    failwith
      (Printf.sprintf
         "the event log has schema version %d, but this ddf reads only up to \
          version %d. Upgrade ddf."
         found schema_version)

let configure db =
  Sqlite3.busy_timeout db busy_timeout_ms;
  refuse_newer_schema db;
  exec_ok db "PRAGMA journal_mode=WAL";
  exec_ok db schema;
  if user_version db < schema_version then
    exec_ok db (Printf.sprintf "PRAGMA user_version = %d" schema_version)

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
let columns = "ts, op_id, item_id, kind, src, dest, cwd, argv, detail"

let values d =
  Sqlite3.Data.
    [
      FLOAT d.ts;
      TEXT (Ids.to_string d.op_id);
      text (Option.map Ids.to_string d.item_id);
      TEXT (kind_to_string d.kind);
      text d.src;
      text d.dest;
      TEXT d.cwd;
      TEXT d.argv;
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

let append db d =
  run_insert db
    (Printf.sprintf "INSERT INTO events (%s) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
       columns)
    (values d)
  |> Result.map ignore

(* One statement, so the check and the insert are atomic. *)
let append_if_latest db ~latest_seq d =
  match d.item_id with
  | None -> Error "append_if_latest needs an event with an item"
  | Some item_id ->
      run_insert db
        (Printf.sprintf
           "INSERT INTO events (%s) SELECT ?, ?, ?, ?, ?, ?, ?, ?, ? WHERE \
            (SELECT MAX(seq) FROM events WHERE item_id = ?) = ?"
           columns)
        (values d
        @ Sqlite3.Data.
            [ TEXT (Ids.to_string item_id); INT (Int64.of_int latest_seq) ])
      |> Result.map (function 0 -> `Superseded | _ -> `Appended)

let column_text stmt i =
  match Sqlite3.column stmt i with Sqlite3.Data.TEXT s -> Some s | _ -> None

let row_to_event stmt =
  let ( let* ) = Option.bind in
  let* op_id = Option.bind (column_text stmt 2) Ids.of_string in
  let* kind = Option.bind (column_text stmt 4) kind_of_string in
  let* cwd = column_text stmt 7 in
  let* argv = column_text stmt 8 in
  Some
    {
      seq = Sqlite3.column_int stmt 0;
      event =
        {
          ts = Sqlite3.column_double stmt 1;
          op_id;
          item_id = Option.bind (column_text stmt 3) Ids.of_string;
          kind;
          src = column_text stmt 5;
          dest = column_text stmt 6;
          cwd;
          argv;
          detail = column_text stmt 9;
        };
    }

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

let all db =
  select db
    "SELECT seq, ts, op_id, item_id, kind, src, dest, cwd, argv, detail FROM \
     events ORDER BY seq"
    ~bind:(fun _ -> Sqlite3.Rc.OK)
    ~row:row_to_event

let last_gc db =
  select db "SELECT ts FROM events WHERE kind = ? ORDER BY seq DESC LIMIT 1"
    ~bind:(fun stmt -> Sqlite3.bind_text stmt 1 (kind_to_string Gc_ran))
    ~row:(fun stmt -> Some (Sqlite3.column_double stmt 0))
  |> Result.map (function [] -> None | ts :: _ -> Some ts)

let read path = Result.join (with_db path all)
