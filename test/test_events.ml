open Ddf

let id n = Ids.of_string (Printf.sprintf "%016x" n) |> Option.get

let draft ?(ts = 1_700_000_000.) ?(op = 1) ?item ?(kind = Events.Discarded) ?src
    ?dest ?(cwd = "/work") ?(argv = "ddf x") ?detail () : Events.draft =
  {
    ts;
    op_id = id op;
    item_id = Option.map id item;
    kind;
    src;
    dest;
    cwd;
    argv;
    detail;
  }

let show_draft (d : Events.draft) =
  let opt = function None -> "-" | Some s -> s in
  Printf.sprintf
    "{ts=%h op=%s item=%s kind=%s src=%s dest=%s cwd=%s argv=%s detail=%s}" d.ts
    (Ids.to_string d.op_id)
    (opt (Option.map Ids.to_string d.item_id))
    (Events.kind_to_string d.kind)
    (opt d.src) (opt d.dest) d.cwd d.argv (opt d.detail)

let draft_t =
  Alcotest.testable
    (fun fmt d -> Format.pp_print_string fmt (show_draft d))
    ( = )

let kind_t =
  Alcotest.testable
    (fun fmt k -> Format.pp_print_string fmt (Events.kind_to_string k))
    ( = )

let all_kinds : Events.kind list =
  [
    Discarded;
    Discard_failed;
    Restored;
    Restore_failed;
    Purged;
    Observed_expired;
    Gc_ran;
  ]

let ok = function
  | Ok v -> v
  | Error e -> Alcotest.failf "unexpected error: %s" e

let append_ok db d = ok (Events.append db d)
let with_db_ok path f = ok (Events.with_db path f)

let with_db_path f =
  Test_support.with_tmp_dir (fun dir -> f (Filename.concat dir "ddf.db"))

let query path sql =
  let db = Sqlite3.db_open ~mode:`READONLY path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close db))
    (fun () ->
      let rows = ref [] in
      let rc =
        Sqlite3.exec db
          ~cb:(fun row _ ->
            rows :=
              Array.to_list (Array.map (Option.value ~default:"NULL") row)
              :: !rows)
          sql
      in
      if rc <> Sqlite3.Rc.OK then Alcotest.failf "query failed: %s" sql;
      List.rev !rows)

let scalar path sql =
  match query path sql with
  | [ [ v ] ] -> v
  | _ -> Alcotest.failf "expected one value from %s" sql

let child_env_var = "DDF_EVENTS_TEST_CHILD"

let run_child spec =
  match String.split_on_char '|' spec with
  | [ "append"; path; op; count ] -> (
      let op = int_of_string op and count = int_of_string count in
      let append_all db =
        List.init count (fun n ->
            Events.append db
              (draft ~op ~item:((op * 1000) + n) ~src:"/work/a" ~dest:"/g/a" ()))
      in
      match Events.with_db path append_all with
      | Ok results when List.for_all Result.is_ok results -> 0
      | Ok _ -> 1
      | Error _ -> 2)
  | [ "open"; path ] -> (
      match Events.with_db path ignore with Ok () -> 0 | Error _ -> 2)
  | [ "hold"; path; seconds ] ->
      let raw = Sqlite3.db_open path in
      Sqlite3.busy_timeout raw 5000;
      if Sqlite3.exec raw "BEGIN IMMEDIATE" <> Sqlite3.Rc.OK then 2
      else (
        print_string "x";
        flush stdout;
        Unix.sleepf (float_of_string seconds);
        ignore (Sqlite3.exec raw "COMMIT");
        0)
  | _ -> 64

let () =
  match Sys.getenv_opt child_env_var with
  | None -> ()
  | Some spec -> (
      match run_child spec with code -> exit code | exception _ -> exit 3)

let spawn_child ?(stdout = Unix.stdout) spec =
  let env =
    Array.append [| child_env_var ^ "=" ^ spec |] (Unix.environment ())
  in
  Unix.create_process_env Sys.executable_name [| Sys.executable_name |] env
    Unix.stdin stdout Unix.stderr

let test_kind_strings_match_spec () =
  let names = List.map Events.kind_to_string all_kinds in
  Alcotest.(check (list string))
    "stored names"
    [
      "discarded";
      "discard_failed";
      "restored";
      "restore_failed";
      "purged";
      "observed_expired";
      "gc_ran";
    ]
    names

let test_kind_strings_round_trip () =
  List.iter
    (fun k ->
      Alcotest.(check (option kind_t))
        (Events.kind_to_string k) (Some k)
        (Events.kind_of_string (Events.kind_to_string k)))
    all_kinds

let test_kind_of_string_rejects_unknown () =
  List.iter
    (fun s -> Alcotest.(check (option kind_t)) s None (Events.kind_of_string s))
    [ ""; "Discarded"; "discard"; "gc_ran "; "nonsense" ]

let test_open_creates_schema () =
  with_db_path (fun path ->
      with_db_ok path ignore;
      let columns =
        query path
          "SELECT name, type, \"notnull\", pk FROM pragma_table_info('events')"
      in
      Alcotest.(check (list (list string)))
        "columns"
        [
          [ "seq"; "INTEGER"; "0"; "1" ];
          [ "ts"; "REAL"; "1"; "0" ];
          [ "op_id"; "TEXT"; "1"; "0" ];
          [ "item_id"; "TEXT"; "0"; "0" ];
          [ "kind"; "TEXT"; "1"; "0" ];
          [ "src"; "TEXT"; "0"; "0" ];
          [ "dest"; "TEXT"; "0"; "0" ];
          [ "detail"; "TEXT"; "0"; "0" ];
        ]
        columns;
      Alcotest.(check (list (list string)))
        "ops columns"
        [
          [ "op_id"; "TEXT"; "1"; "1" ];
          [ "cwd"; "TEXT"; "1"; "0" ];
          [ "argv"; "TEXT"; "1"; "0" ];
        ]
        (query path
           "SELECT name, type, \"notnull\", pk FROM pragma_table_info('ops')"))

let test_open_sets_wal_and_user_version () =
  with_db_path (fun path ->
      with_db_ok path ignore;
      Alcotest.(check string)
        "journal_mode" "wal"
        (scalar path "PRAGMA journal_mode");
      Alcotest.(check string)
        "user_version" "2"
        (scalar path "PRAGMA user_version"))

let test_open_refuses_a_newer_schema () =
  with_db_path (fun path ->
      let db = Sqlite3.db_open path in
      ignore (Sqlite3.exec db "PRAGMA user_version = 3");
      ignore (Sqlite3.db_close db);
      (match Events.open_db path with
      | Ok db ->
          Events.close db;
          Alcotest.fail "opened a database from a newer ddf"
      | Error _ -> ());
      Alcotest.(check string)
        "user_version kept" "3"
        (scalar path "PRAGMA user_version"))

(* Schema version 1, frozen as it shipped: every event carried its op's cwd and
   argv, so a batch of n paths stored the command line n times. *)
let v1_schema =
  {|PRAGMA journal_mode=WAL;
CREATE TABLE events (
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
CREATE INDEX events_item_id ON events (item_id);
PRAGMA user_version = 1;|}

(* Seqs have gaps on purpose: the migration must keep them as they are. *)
let v1_rows =
  [
    ( 1,
      draft ~op:1 ~item:10 ~src:"/w1/a" ~dest:"/g/10/a" ~cwd:"/w1"
        ~argv:"ddf a 'b c'" () );
    ( 2,
      draft ~op:1 ~item:11 ~src:"/w1/b c" ~dest:"/g/11/b c" ~cwd:"/w1"
        ~argv:"ddf a 'b c'" () );
    ( 5,
      draft ~ts:1_700_000_100. ~op:2 ~item:10 ~kind:Restored ~src:"/w1/a"
        ~dest:"/g/10/a" ~cwd:"/w2" ~argv:"ddf undo" ~detail:"created /w1" () );
    (7, draft ~ts:1_700_000_200. ~op:3 ~kind:Gc_ran ~cwd:"/" ~argv:"ddf" ());
  ]

let sql_text = function
  | None -> "NULL"
  | Some s -> "'" ^ String.concat "''" (String.split_on_char '\'' s) ^ "'"

let write_v1 ?(user_version = true) path rows =
  let v1_schema =
    if user_version then v1_schema
    else
      String.concat ""
        (String.split_on_char '\n' v1_schema
        |> List.filter (fun l ->
            not (String.starts_with ~prefix:"PRAGMA user_version" l))
        |> List.map (fun l -> l ^ "\n"))
  in
  let db = Sqlite3.db_open path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close db))
    (fun () ->
      let exec sql =
        if Sqlite3.exec db sql <> Sqlite3.Rc.OK then
          Alcotest.failf "v1 setup failed: %s: %s" sql (Sqlite3.errmsg db)
      in
      exec v1_schema;
      List.iter
        (fun (seq, (d : Events.draft)) ->
          exec
            (Printf.sprintf
               "INSERT INTO events VALUES (%d, %.17g, %s, %s, %s, %s, %s, %s, \
                %s, %s)"
               seq d.ts
               (sql_text (Some (Ids.to_string d.op_id)))
               (sql_text (Option.map Ids.to_string d.item_id))
               (sql_text (Some (Events.kind_to_string d.kind)))
               (sql_text d.src) (sql_text d.dest) (sql_text (Some d.cwd))
               (sql_text (Some d.argv)) (sql_text d.detail)))
        rows)

let read_all path =
  with_db_ok path (fun db ->
      List.map (fun (e : Events.t) -> (e.seq, e.event)) (ok (Events.all db)))

let check_v1_migrated path =
  Alcotest.(check (list (pair int draft_t))) "events" v1_rows (read_all path);
  Alcotest.(check string) "user_version" "2" (scalar path "PRAGMA user_version");
  Alcotest.(check (list (list string)))
    "one ops row per op"
    [
      [ Ids.to_string (id 1); "/w1"; "ddf a 'b c'" ];
      [ Ids.to_string (id 2); "/w2"; "ddf undo" ];
      [ Ids.to_string (id 3); "/"; "ddf" ];
    ]
    (query path "SELECT op_id, cwd, argv FROM ops ORDER BY op_id");
  Alcotest.(check (list (list string)))
    "events no longer carry cwd or argv" []
    (query path
       "SELECT name FROM pragma_table_info('events') WHERE name IN ('cwd', \
        'argv')")

let test_migrates_a_v1_log () =
  with_db_path (fun path ->
      write_v1 path v1_rows;
      check_v1_migrated path)

let test_migration_runs_once () =
  with_db_path (fun path ->
      write_v1 path v1_rows;
      with_db_ok path ignore;
      let schema_after_first = scalar path "PRAGMA schema_version" in
      with_db_ok path ignore;
      Alcotest.(check string)
        "second open leaves the schema alone" schema_after_first
        (scalar path "PRAGMA schema_version");
      check_v1_migrated path)

(* A v1 log whose user_version was never written, as after a crash between
   creating the table and setting the version: its shape decides. *)
let test_migrates_a_v1_log_without_a_version () =
  with_db_path (fun path ->
      write_v1 ~user_version:false path v1_rows;
      Alcotest.(check string)
        "setup: version 0" "0"
        (scalar path "PRAGMA user_version");
      check_v1_migrated path)

(* Version 1 could hold one op with different cwd or argv on different rows.
   The first row by seq wins, for every event of the op. *)
let test_migration_keeps_an_ops_first_values () =
  with_db_path (fun path ->
      let first = draft ~op:1 ~item:1 ~cwd:"/first" ~argv:"ddf first" () in
      let second = draft ~op:1 ~item:2 ~cwd:"/second" ~argv:"ddf second" () in
      write_v1 path [ (1, first); (2, second) ];
      Alcotest.(check (list (pair int draft_t)))
        "events"
        [ (1, first); (2, { second with cwd = "/first"; argv = "ddf first" }) ]
        (read_all path))

let test_concurrent_opens_migrate_once () =
  with_db_path (fun path ->
      write_v1 path v1_rows;
      let pids = List.init 4 (fun _ -> spawn_child ("open|" ^ path)) in
      let codes =
        List.map
          (fun pid ->
            match Unix.waitpid [] pid with _, WEXITED code -> code | _ -> -1)
          pids
      in
      Alcotest.(check (list int)) "every open succeeded" [ 0; 0; 0; 0 ] codes;
      check_v1_migrated path)

let test_an_op_stores_its_command_line_once () =
  with_db_path (fun path ->
      let argv = "ddf " ^ String.make 10_000 'x' in
      let drafts =
        List.init 50 (fun n ->
            draft ~op:1 ~item:n ~src:"/w/a" ~dest:"/g/a" ~argv ())
      in
      with_db_ok path (fun db -> List.iter (append_ok db) drafts);
      Alcotest.(check (list (pair int draft_t)))
        "every event reads back its command line"
        (List.mapi (fun i d -> (i + 1, d)) drafts)
        (read_all path);
      Alcotest.(check string)
        "ops rows" "1"
        (scalar path "SELECT count(*) FROM ops");
      let bytes =
        int_of_string (scalar path "PRAGMA page_count")
        * int_of_string (scalar path "PRAGMA page_size")
      in
      Alcotest.(check bool)
        (Printf.sprintf "log stays small (%d bytes for 50 events)" bytes)
        true (bytes < 100_000))

(* Reading back n events of one op holds the command line once, not n times:
   with a 30 KB command line, 300 copies would allocate 9 MB. *)
let test_reading_an_op_allocates_its_command_line_once () =
  with_db_path (fun path ->
      let argv = "ddf " ^ String.make 30_000 'x' in
      with_db_ok path (fun db ->
          List.iter
            (fun n ->
              append_ok db
                (draft ~op:1 ~item:n ~src:"/w/a" ~dest:"/g/a" ~argv ()))
            (List.init 300 Fun.id));
      let allocated_bytes () =
        let s = Stdlib.Gc.quick_stat () in
        (s.minor_words +. s.major_words -. s.promoted_words) *. 8.
      in
      let before = allocated_bytes () in
      let events = ok (Events.read path) in
      let allocated = allocated_bytes () -. before in
      Alcotest.(check int) "events" 300 (List.length events);
      Alcotest.(check bool)
        (Printf.sprintf "read allocated %.0f bytes, want under 2 MB" allocated)
        true
        Float.(allocated < 2_000_000.))

let test_append_if_latest_skips_a_superseded_item () =
  with_db_path (fun path ->
      with_db_ok path (fun db ->
          let on_item kind = draft ~item:7 ~kind ~src:"/w/a" ~dest:"/g/a" () in
          append_ok db (on_item Discarded);
          append_ok db (on_item Restored);
          let outcome_t =
            Alcotest.testable
              (fun fmt o ->
                Format.pp_print_string fmt
                  (match o with
                  | `Appended -> "Appended"
                  | `Superseded -> "Superseded"))
              ( = )
          in
          Alcotest.check outcome_t "a stale seq is superseded" `Superseded
            (ok
               (Events.append_if_latest db ~item_id:(id 7) ~latest_seq:1
                  (on_item Observed_expired)));
          Alcotest.check outcome_t "the current seq appends" `Appended
            (ok
               (Events.append_if_latest db ~item_id:(id 7) ~latest_seq:2
                  (on_item Observed_expired)));
          Alcotest.(check (list kind_t))
            "kinds"
            [ Discarded; Restored; Observed_expired ]
            (List.map (fun (e : Events.t) -> e.event.kind) (ok (Events.all db)))))

let test_append_waits_for_a_competing_writer () =
  with_db_path (fun path ->
      with_db_ok path ignore;
      let hold_seconds = 0.6 in
      let ready_r, ready_w = Unix.pipe ~cloexec:true () in
      let pid =
        spawn_child ~stdout:ready_w
          (Printf.sprintf "hold|%s|%f" path hold_seconds)
      in
      Unix.close ready_w;
      let buf = Bytes.create 1 in
      let signalled = Unix.read ready_r buf 0 1 = 1 in
      Unix.close ready_r;
      if not signalled then (
        ignore (Unix.waitpid [] pid);
        Alcotest.fail "competing writer never took the lock");
      let started = Unix.gettimeofday () in
      let result =
        Events.with_db path (fun db -> Events.append db (draft ()))
      in
      let waited = Unix.gettimeofday () -. started in
      ignore (Unix.waitpid [] pid);
      Alcotest.(check (result unit string))
        "append succeeded" (Ok ()) (Result.join result);
      Alcotest.(check bool)
        (Printf.sprintf "append waited for the lock (%.2fs)" waited)
        true
        (waited >= hold_seconds *. 0.5))

let test_reopen_keeps_events () =
  with_db_path (fun path ->
      with_db_ok path (fun db -> append_ok db (draft ~op:1 ()));
      with_db_ok path (fun db -> append_ok db (draft ~op:2 ()));
      let seen =
        with_db_ok path (fun db ->
            List.map (fun (e : Events.t) -> e.seq) (ok (Events.all db)))
      in
      Alcotest.(check (list int)) "seqs" [ 1; 2 ] seen;
      Alcotest.(check string)
        "user_version" "2"
        (scalar path "PRAGMA user_version"))

let test_round_trips_every_kind () =
  with_db_path (fun path ->
      let drafts =
        List.mapi
          (fun i kind ->
            draft ~op:(i + 1) ~item:(i + 100) ~kind ~src:"/work/a"
              ~dest:"/store/graveyard/x/a" ~detail:"note" ())
          all_kinds
      in
      let stored =
        with_db_ok path (fun db ->
            List.iter (append_ok db) drafts;
            ok (Events.all db))
      in
      Alcotest.(check (list draft_t))
        "drafts" drafts
        (List.map (fun (e : Events.t) -> e.event) stored))

let test_round_trips_optional_fields_when_none () =
  with_db_path (fun path ->
      let d = draft ~kind:Gc_ran () in
      let stored =
        with_db_ok path (fun db ->
            append_ok db d;
            ok (Events.all db))
      in
      Alcotest.(check (list draft_t))
        "draft" [ d ]
        (List.map (fun (e : Events.t) -> e.event) stored);
      Alcotest.(check string)
        "item_id is SQL NULL" "1"
        (scalar path
           "SELECT count(*) FROM events WHERE item_id IS NULL AND src IS NULL \
            AND dest IS NULL AND detail IS NULL"))

let test_round_trips_optional_fields_when_set () =
  with_db_path (fun path ->
      let d =
        draft ~item:7 ~src:"/work/a b" ~dest:"/g/7/a b" ~detail:"created a/b" ()
      in
      let stored =
        with_db_ok path (fun db ->
            append_ok db d;
            ok (Events.all db))
      in
      Alcotest.(check (list draft_t))
        "draft" [ d ]
        (List.map (fun (e : Events.t) -> e.event) stored))

let test_round_trips_hostile_text_and_fractional_ts () =
  with_db_path (fun path ->
      let d =
        draft ~ts:1_700_000_000.123456
          ~src:"/work/it's \"quoted\"; DROP TABLE events; --"
          ~argv:"ddf 'a b' \"c\" \n tab\t unicode é 日本" ~detail:"line1\nline2"
          ()
      in
      let stored =
        with_db_ok path (fun db ->
            append_ok db d;
            ok (Events.all db))
      in
      Alcotest.(check (list draft_t))
        "draft" [ d ]
        (List.map (fun (e : Events.t) -> e.event) stored))

let test_append_never_rewrites_earlier_rows () =
  with_db_path (fun path ->
      let first = draft ~op:1 ~argv:"first" () in
      with_db_ok path (fun db ->
          append_ok db first;
          append_ok db (draft ~op:2 ~argv:"second" ()));
      let stored = ok (Events.read path) in
      Alcotest.(check (list draft_t))
        "first row intact" [ first ]
        (List.filteri
           (fun i _ -> i = 0)
           (List.map (fun (e : Events.t) -> e.event) stored)))

let test_all_orders_by_seq () =
  with_db_path (fun path ->
      let stored =
        with_db_ok path (fun db ->
            List.iter
              (fun ts -> append_ok db (draft ~ts ~op:(int_of_float ts) ()))
              [ 30.; 10.; 20. ];
            ok (Events.all db))
      in
      Alcotest.(check (list int))
        "seqs" [ 1; 2; 3 ]
        (List.map (fun (e : Events.t) -> e.seq) stored);
      Alcotest.(check (list (float 0.)))
        "ts follow insertion, not value" [ 30.; 10.; 20. ]
        (List.map (fun (e : Events.t) -> e.event.ts) stored))

let test_all_on_empty_log_is_empty () =
  with_db_path (fun path ->
      Alcotest.(check int) "events" 0 (List.length (ok (Events.read path))))

let test_last_gc_is_none_without_gc () =
  with_db_path (fun path ->
      let result =
        with_db_ok path (fun db ->
            append_ok db (draft ~kind:Discarded ~item:1 ());
            ok (Events.last_gc db))
      in
      Alcotest.(check (option (float 0.))) "last_gc" None result)

let test_last_gc_picks_newest_gc_ran () =
  with_db_path (fun path ->
      let result =
        with_db_ok path (fun db ->
            append_ok db (draft ~kind:Gc_ran ~ts:100. ~op:1 ());
            append_ok db (draft ~kind:Gc_ran ~ts:300. ~op:2 ());
            append_ok db (draft ~kind:Discarded ~ts:900. ~item:1 ~op:3 ());
            ok (Events.last_gc db))
      in
      Alcotest.(check (option (float 0.))) "last_gc" (Some 300.) result)

let test_with_db_returns_callback_result () =
  with_db_path (fun path ->
      Alcotest.(check (result int string))
        "result" (Ok 42)
        (Events.with_db path (fun _ -> 42)))

let test_with_db_closes_after_success () =
  with_db_path (fun path ->
      let escaped = ref None in
      with_db_ok path (fun db -> escaped := Some db);
      let db = Option.get !escaped in
      Alcotest.(check bool)
        "handle is unusable after with_db" true
        (Result.is_error (Events.append db (draft ()))))

let test_with_db_closes_when_callback_raises () =
  with_db_path (fun path ->
      let escaped = ref None in
      (try
         with_db_ok path (fun db ->
             escaped := Some db;
             append_ok db (draft ~argv:"before raise" ());
             raise Exit)
       with Exit -> ());
      let db = Option.get !escaped in
      Alcotest.(check bool)
        "handle is unusable after the raise" true
        (Result.is_error (Events.append db (draft ())));
      let argvs =
        with_db_ok path (fun db ->
            List.map (fun (e : Events.t) -> e.event.argv) (ok (Events.all db)))
      in
      Alcotest.(check (list string))
        "reopen sees the earlier append" [ "before raise" ] argvs)

let test_open_fails_when_parent_directory_is_missing () =
  Test_support.with_tmp_dir (fun dir ->
      let path = Filename.concat dir "missing/ddf.db" in
      (match Events.open_db path with
      | Ok db ->
          Events.close db;
          Alcotest.fail "expected Error"
      | Error msg ->
          Alcotest.(check bool) "message is not empty" true (msg <> ""));
      Alcotest.(check bool)
        "parent not created" false
        (Test_support.exists (Filename.concat dir "missing"));
      Alcotest.(check bool)
        "with_db agrees" true
        (Result.is_error (Events.with_db path ignore)))

let test_open_fails_cleanly_when_file_is_not_a_database () =
  with_db_path (fun path ->
      Test_support.write_file path "this is not a sqlite database, just text\n";
      match Events.open_db path with
      | Ok db ->
          Events.close db;
          Alcotest.fail "expected Error"
      | Error msg ->
          Alcotest.(check bool) "message is not empty" true (msg <> ""))

let test_open_fails_cleanly_when_path_is_a_directory () =
  Test_support.with_tmp_dir (fun dir ->
      let path = Filename.concat dir "ddf.db" in
      Test_support.mkdir_p path;
      Alcotest.(check bool) "error" true (Result.is_error (Events.open_db path)))

let children = 3
let per_child = 150

let test_concurrent_processes_append_without_losing_events () =
  with_db_path (fun path ->
      let pids =
        List.init children (fun i ->
            spawn_child
              (Printf.sprintf "append|%s|%d|%d" path (i + 1) per_child))
      in
      let statuses =
        List.map
          (fun pid ->
            match Unix.waitpid [] pid with
            | _, Unix.WEXITED code -> code
            | _, Unix.WSIGNALED s -> -1000 - s
            | _, Unix.WSTOPPED s -> -2000 - s)
          pids
      in
      Alcotest.(check (list int))
        "child exit codes"
        (List.init children (fun _ -> 0))
        statuses;
      let stored = ok (Events.read path) in
      Alcotest.(check int)
        "total events" (children * per_child) (List.length stored);
      Alcotest.(check (list int))
        "seqs are contiguous"
        (List.init (children * per_child) (fun i -> i + 1))
        (List.map (fun (e : Events.t) -> e.seq) stored);
      for child = 1 to children do
        let mine =
          List.filter (fun (e : Events.t) -> e.event.op_id = id child) stored
        in
        Alcotest.(check int)
          (Printf.sprintf "events from child %d" child)
          per_child (List.length mine)
      done)

let () =
  Test_support.run "Events"
    [
      ( "kind",
        [
          Alcotest.test_case "kind names match the spec" `Quick
            test_kind_strings_match_spec;
          Alcotest.test_case "every kind round-trips through its string" `Quick
            test_kind_strings_round_trip;
          Alcotest.test_case "kind_of_string rejects unknown strings" `Quick
            test_kind_of_string_rejects_unknown;
        ] );
      ( "schema",
        [
          Alcotest.test_case "open_db creates the events table from the spec"
            `Quick test_open_creates_schema;
          Alcotest.test_case "open_db sets WAL and user_version 2" `Quick
            test_open_sets_wal_and_user_version;
          Alcotest.test_case "append waits for a competing writer" `Slow
            test_append_waits_for_a_competing_writer;
          Alcotest.test_case "reopening keeps events and the schema version"
            `Quick test_reopen_keeps_events;
        ] );
      ( "round trip",
        [
          Alcotest.test_case "every kind round-trips" `Quick
            test_round_trips_every_kind;
          Alcotest.test_case "optional fields round-trip as None" `Quick
            test_round_trips_optional_fields_when_none;
          Alcotest.test_case "optional fields round-trip when set" `Quick
            test_round_trips_optional_fields_when_set;
          Alcotest.test_case
            "quotes, newlines, unicode and fractional ts survive" `Quick
            test_round_trips_hostile_text_and_fractional_ts;
          Alcotest.test_case "a later append leaves earlier rows unchanged"
            `Quick test_append_never_rewrites_earlier_rows;
        ] );
      ( "queries",
        [
          Alcotest.test_case "all orders by seq, not by ts" `Quick
            test_all_orders_by_seq;
          Alcotest.test_case "all on an empty log is empty" `Quick
            test_all_on_empty_log_is_empty;
          Alcotest.test_case "last_gc is None without a Gc_ran event" `Quick
            test_last_gc_is_none_without_gc;
          Alcotest.test_case "last_gc picks the newest Gc_ran" `Quick
            test_last_gc_picks_newest_gc_ran;
          Alcotest.test_case "append_if_latest skips a superseded item" `Quick
            test_append_if_latest_skips_a_superseded_item;
        ] );
      ( "with_db",
        [
          Alcotest.test_case "returns the callback result" `Quick
            test_with_db_returns_callback_result;
          Alcotest.test_case "closes the handle after success" `Quick
            test_with_db_closes_after_success;
          Alcotest.test_case "closes the handle when the callback raises" `Quick
            test_with_db_closes_when_callback_raises;
        ] );
      ( "migration",
        [
          Alcotest.test_case "migrates a version 1 log" `Quick
            test_migrates_a_v1_log;
          Alcotest.test_case "migrates only once" `Quick
            test_migration_runs_once;
          Alcotest.test_case "migrates a version 1 log without a version" `Quick
            test_migrates_a_v1_log_without_a_version;
          Alcotest.test_case "migration keeps an op's first cwd and argv" `Quick
            test_migration_keeps_an_ops_first_values;
          Alcotest.test_case "four processes migrate one log at once" `Slow
            test_concurrent_opens_migrate_once;
          Alcotest.test_case "an op stores its command line once" `Quick
            test_an_op_stores_its_command_line_once;
          Alcotest.test_case "reading an op allocates its command line once"
            `Quick test_reading_an_op_allocates_its_command_line_once;
        ] );
      ( "open failures",
        [
          Alcotest.test_case "fails cleanly when the parent dir is missing"
            `Quick test_open_fails_when_parent_directory_is_missing;
          Alcotest.test_case "fails cleanly when the file is not a database"
            `Quick test_open_fails_cleanly_when_file_is_not_a_database;
          Alcotest.test_case "fails cleanly when the path is a directory" `Quick
            test_open_fails_cleanly_when_path_is_a_directory;
          Alcotest.test_case "refuses a schema newer than this ddf" `Quick
            test_open_refuses_a_newer_schema;
        ] );
      ( "concurrency",
        [
          Alcotest.test_case
            "concurrent processes append every event without errors" `Slow
            test_concurrent_processes_append_without_losing_events;
        ] );
    ]
