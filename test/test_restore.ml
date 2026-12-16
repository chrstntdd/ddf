open Lib
module T = Test_support

let now = 1_700_000_000.
let id s = Ids.of_string s |> Option.get
let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected: %s" e
let strings = Alcotest.(list string)

type payload = File of string | Dir of (string * string) list

let write_event (store : Store.t) (draft : Events.draft) =
  T.mkdir_p store.root;
  ok (Events.with_db store.db (fun db -> ok (Events.append db draft)))

let discard ?(store_kind = Store.Env) ?(ts = now -. 60.) ?(argv = "ddf x") ~root
    ~op ~item ~src payload =
  let store = Store.of_root store_kind root in
  let item_dir = Filename.concat store.graveyard item in
  let dest = Filename.concat item_dir (Filename.basename src) in
  T.mkdir_p item_dir;
  (match payload with
  | File contents -> T.write_file dest contents
  | Dir files ->
      T.mkdir_p dest;
      List.iter
        (fun (name, contents) ->
          T.write_file (Filename.concat dest name) contents)
        files);
  write_event store
    {
      ts;
      op_id = id op;
      item_id = Some (id item);
      kind = Discarded;
      src = Some src;
      dest = Some dest;
      actor = "user";
      cwd = Filename.dirname src;
      argv;
      detail = None;
    };
  dest

let events (store : Store.t) = ok (Events.with_db store.db Events.all)

let events_of_kind store kind =
  List.filter (fun (e : Events.t) -> e.event.kind = kind) (events store)

let kinds store = List.map (fun (e : Events.t) -> e.event.kind) (events store)

type run = { code : Ctx.Exit_code.t; out : string list; err : string list }

let run_with ?(env = []) ?argv ~cwd ~home f =
  let ctx, io = T.ctx ~env ~now ?argv ~cwd ~home () in
  let code = f ctx in
  { code; out = T.lines io.out; err = T.lines io.err }

type fixture = {
  dir : string;
  work : string;
  root : string;
  env : (string * string) list;
}

let with_fixture f =
  T.with_tmp_dir (fun dir ->
      let work = Filename.concat dir "work" in
      T.mkdir_p work;
      let root = Filename.concat dir "store" in
      f { dir; work; root; env = [ ("DDF_HOME", root) ] })

let undo ?(anywhere = false) ?target ?cwd fx =
  run_with ~env:fx.env ~argv:[ "ddf"; "undo" ]
    ~cwd:(Option.value cwd ~default:fx.work) ~home:fx.dir (fun ctx ->
      Cmd_restore.undo ctx ~anywhere target)

let restore ?cwd fx targets =
  run_with ~env:fx.env ~argv:("ddf" :: "restore" :: targets)
    ~cwd:(Option.value cwd ~default:fx.work) ~home:fx.dir (fun ctx ->
      Cmd_restore.restore ctx targets)

let code_t =
  Alcotest.testable
    (fun fmt c -> Format.pp_print_int fmt (Ctx.Exit_code.to_int c))
    ( = )

let check_code msg expected (r : run) =
  Alcotest.check code_t msg expected r.code

let store_of fx = Store.of_root Store.Env fx.root
let in_work fx name = Filename.concat fx.work name
let op_a = "aaaa000000000001"
let op_b = "bbbb000000000002"
let item n = Printf.sprintf "%04x000000000000" n

let test_undo_restores_every_item_of_the_newest_op_in_scope () =
  with_fixture (fun fx ->
      ignore
        (discard ~root:fx.root ~ts:(now -. 7200.) ~op:op_a ~item:(item 1)
           ~src:(in_work fx "old.txt") (File "old"));
      ignore
        (discard ~root:fx.root ~ts:(now -. 240.) ~argv:"ddf dist build" ~op:op_b
           ~item:(item 2) ~src:(in_work fx "dist") (File "d"));
      ignore
        (discard ~root:fx.root ~ts:(now -. 240.) ~argv:"ddf dist build" ~op:op_b
           ~item:(item 3) ~src:(in_work fx "build")
           (Dir [ ("out.js", "js") ]));
      let r = undo fx in
      check_code "exit" Ok r;
      Alcotest.(check string) "dist" "d" (T.read_file (in_work fx "dist"));
      Alcotest.(check string)
        "build/out.js" "js"
        (T.read_file (in_work fx "build/out.js"));
      Alcotest.(check bool)
        "older op untouched" false
        (T.exists (in_work fx "old.txt"));
      Alcotest.check strings "output"
        [
          "restored dist";
          "restored build";
          "restored 2 items from op bbbb (ddf dist build, 4m ago)";
        ]
        r.err;
      Alcotest.check strings "stdout empty" [] r.out;
      Alcotest.(check int)
        "two restored events" 2
        (List.length (events_of_kind (store_of fx) Restored)))

let test_second_undo_walks_to_the_previous_op () =
  with_fixture (fun fx ->
      ignore
        (discard ~root:fx.root ~ts:(now -. 7200.) ~argv:"ddf old.txt" ~op:op_a
           ~item:(item 1) ~src:(in_work fx "old.txt") (File "old"));
      ignore
        (discard ~root:fx.root ~ts:(now -. 60.) ~op:op_b ~item:(item 2)
           ~src:(in_work fx "new.txt") (File "new"));
      let first = undo fx in
      Alcotest.(check bool)
        "new restored" true
        (T.exists (in_work fx "new.txt"));
      Alcotest.(check bool)
        "old still discarded" false
        (T.exists (in_work fx "old.txt"));
      let second = undo fx in
      check_code "first" Ok first;
      check_code "second" Ok second;
      Alcotest.(check string)
        "old restored" "old"
        (T.read_file (in_work fx "old.txt"));
      Alcotest.check strings "second output"
        [
          "restored old.txt";
          "restored 1 item from op aaaa (ddf old.txt, 2h ago)";
        ]
        second.err;
      check_code "third" Failed (undo fx))

let test_undo_ignores_ops_outside_cwd_unless_anywhere () =
  with_fixture (fun fx ->
      let elsewhere = Filename.concat fx.dir "elsewhere/file.txt" in
      ignore
        (discard ~root:fx.root ~op:op_a ~item:(item 1) ~src:elsewhere (File "e"));
      T.mkdir_p (Filename.dirname elsewhere);
      let scoped = undo fx in
      check_code "scoped" Failed scoped;
      Alcotest.check strings "scoped message"
        [ Printf.sprintf "nothing to undo under %s (try --anywhere)" fx.work ]
        scoped.err;
      Alcotest.(check bool) "not restored" false (T.exists elsewhere);
      let wide = undo ~anywhere:true fx in
      check_code "anywhere" Ok wide;
      Alcotest.(check string) "restored" "e" (T.read_file elsewhere);
      Alcotest.check strings "path shown absolute"
        [
          "restored " ^ elsewhere;
          "restored 1 item from op aaaa (ddf x, 1m ago)";
        ]
        wide.err)

let test_undo_with_nothing_to_undo_exits_1_with_the_message () =
  with_fixture (fun fx ->
      let r = undo fx in
      check_code "exit" Failed r;
      Alcotest.check strings "message"
        [ Printf.sprintf "nothing to undo under %s (try --anywhere)" fx.work ]
        r.err;
      let wide = undo ~anywhere:true fx in
      check_code "anywhere exit" Failed wide;
      Alcotest.check strings "anywhere message" [ "nothing to undo" ] wide.err)

let two_ops fx =
  ignore
    (discard ~root:fx.root ~ts:(now -. 300.) ~op:op_a ~item:(item 1)
       ~src:(in_work fx "a.txt") (File "a"));
  ignore
    (discard ~root:fx.root ~ts:(now -. 100.) ~op:op_b ~item:(item 2)
       ~src:(in_work fx "b.txt") (File "b"))

let test_undo_by_op_id_prefix_restores_that_op () =
  with_fixture (fun fx ->
      two_ops fx;
      let r = undo ~target:"aaaa" fx in
      check_code "exit" Ok r;
      Alcotest.(check bool) "a restored" true (T.exists (in_work fx "a.txt"));
      Alcotest.(check bool) "b untouched" false (T.exists (in_work fx "b.txt"));
      Alcotest.check strings "output"
        [ "restored a.txt"; "restored 1 item from op aaaa (ddf x, 5m ago)" ]
        r.err)

let test_undo_by_item_id_prefix_restores_that_item () =
  with_fixture (fun fx ->
      two_ops fx;
      let r = undo ~target:"0002" fx in
      check_code "exit" Ok r;
      Alcotest.(check bool) "b restored" true (T.exists (in_work fx "b.txt"));
      Alcotest.(check bool) "a untouched" false (T.exists (in_work fx "a.txt")))

let test_restore_by_path_picks_the_newest_of_two_copies () =
  with_fixture (fun fx ->
      let src = in_work fx "notes.txt" in
      ignore
        (discard ~root:fx.root ~ts:(now -. 500.) ~op:op_a ~item:(item 1) ~src
           (File "older"));
      ignore
        (discard ~root:fx.root ~ts:(now -. 50.) ~op:op_b ~item:(item 2) ~src
           (File "newer"));
      let r = restore fx [ "notes.txt" ] in
      check_code "exit" Ok r;
      Alcotest.(check string) "newest content" "newer" (T.read_file src);
      Alcotest.check strings "output" [ "restored notes.txt" ] r.err;
      let again = restore fx [ "notes.txt" ] in
      check_code "second exit" Ok again;
      Alcotest.(check bool)
        "second copy goes beside" true
        (T.exists (src ^ ".restored-" ^ String.sub (item 1) 0 8)))

let test_ambiguous_prefix_lists_candidates_and_exits_1 () =
  with_fixture (fun fx ->
      ignore
        (discard ~root:fx.root ~ts:(now -. 300.) ~op:op_a
           ~item:"7f3a100000000000" ~src:(in_work fx "one.txt") (File "1"));
      ignore
        (discard ~root:fx.root ~ts:(now -. 100.) ~op:op_b
           ~item:"7f3a200000000000" ~src:(in_work fx "two.txt") (File "2"));
      let r = restore fx [ "7f3a" ] in
      check_code "exit" Failed r;
      Alcotest.check strings "candidates"
        [
          "-- AMBIGUOUS TARGET";
          "";
          "'7f3a' matches more than one thing:";
          "";
          "    7f3a2  two.txt";
          "    7f3a1  one.txt";
          "";
          "Hint: Use a longer ID prefix to pick one.";
          "";
        ]
        r.err;
      Alcotest.(check bool)
        "nothing restored" false
        (T.exists (in_work fx "one.txt") || T.exists (in_work fx "two.txt"));
      Alcotest.(check int)
        "no restored events" 0
        (List.length (events_of_kind (store_of fx) Restored)))

let test_unknown_target_exits_1 () =
  with_fixture (fun fx ->
      two_ops fx;
      let r = restore fx [ "nope" ] in
      check_code "exit" Failed r;
      let no_match =
        [
          "-- NOTHING MATCHES";
          "";
          "I cannot find a discarded item or operation that matches 'nope'.";
          "";
          "Hint: `ddf list --anywhere` shows everything you can restore.";
          "";
        ]
      in
      Alcotest.check strings "message" no_match r.err;
      let by_undo = undo ~target:"nope" fx in
      check_code "undo exit" Failed by_undo;
      Alcotest.check strings "undo message" no_match by_undo.err)

let test_conflict_restores_to_a_sibling_and_logs_it () =
  with_fixture (fun fx ->
      let src = in_work fx "foo.ts" in
      T.write_file src "current";
      ignore
        (discard ~root:fx.root ~op:op_a ~item:"7f3a9c1e00000000" ~src
           (File "discarded"));
      let r = restore fx [ "foo.ts" ] in
      let sibling = src ^ ".restored-7f3a9c1e" in
      check_code "exit" Ok r;
      Alcotest.(check string) "original untouched" "current" (T.read_file src);
      Alcotest.(check string) "sibling" "discarded" (T.read_file sibling);
      Alcotest.check strings "output"
        [ "restored foo.ts → foo.ts.restored-7f3a9c1e (original path exists)" ]
        r.err;
      match events_of_kind (store_of fx) Restored with
      | [ e ] ->
          Alcotest.(check bool)
            "detail names the sibling" true
            (match e.event.detail with
            | Some d -> String.ends_with ~suffix:sibling d
            | None -> false)
      | _ -> Alcotest.fail "expected one restored event")

let test_empty_dir_at_the_original_path_is_kept () =
  with_fixture (fun fx ->
      let src = in_work fx "node_modules" in
      T.mkdir_p src;
      ignore
        (discard ~root:fx.root ~op:op_a ~item:"7f3a9c1e00000000" ~src
           (Dir [ ("pkg.json", "discarded") ]));
      let r = restore fx [ "node_modules" ] in
      let sibling = src ^ ".restored-7f3a9c1e" in
      check_code "exit" Ok r;
      Alcotest.(check bool)
        "original still empty" false
        (T.exists (Filename.concat src "pkg.json"));
      Alcotest.(check string)
        "sibling" "discarded"
        (T.read_file (Filename.concat sibling "pkg.json")))

let test_failure_keeps_other_items_and_logs_restore_failed () =
  with_fixture (fun fx ->
      let blocked = in_work fx "blocked.txt" in
      T.write_file blocked "here";
      T.write_file
        (blocked ^ ".restored-" ^ String.sub (item 1) 0 8)
        "also here";
      ignore
        (discard ~root:fx.root ~op:op_a ~item:(item 1) ~src:blocked (File "x"));
      ignore
        (discard ~root:fx.root ~op:op_a ~item:(item 2)
           ~src:(in_work fx "fine.txt") (File "fine"));
      let r = undo fx in
      check_code "exit" Failed r;
      Alcotest.(check string)
        "other item restored" "fine"
        (T.read_file (in_work fx "fine.txt"));
      Alcotest.(check bool)
        "failed item still in graveyard" true
        (T.exists
           (Filename.concat fx.root ("graveyard/" ^ item 1 ^ "/blocked.txt")));
      (match events_of_kind (store_of fx) Restore_failed with
      | [ e ] ->
          Alcotest.(check bool)
            "detail has the error" true (e.event.detail <> None)
      | _ -> Alcotest.fail "expected one restore_failed event");
      Alcotest.(check bool)
        "summary counts one" true
        (List.mem "restored 1 item from op aaaa (ddf x, 1m ago)" r.err);
      Alcotest.(check bool)
        "failure line shown" true
        (List.exists (( = ) "-- CANNOT RESTORE") r.err))

let test_missing_parents_are_created_and_reported () =
  with_fixture (fun fx ->
      let src = in_work fx "a/b/c" in
      ignore (discard ~root:fx.root ~op:op_a ~item:(item 1) ~src (File "deep"));
      T.mkdir_p (in_work fx "a");
      let r = restore fx [ "0001" ] in
      check_code "exit" Ok r;
      Alcotest.(check string) "file back" "deep" (T.read_file src);
      Alcotest.check strings "output" [ "restored a/b/c (created a/b)" ] r.err;
      let mode = (Unix.stat (in_work fx "a/b")).st_perm land 0o777 in
      Alcotest.(check bool)
        "parent is traversable" true
        (mode land 0o700 = 0o700);
      match events_of_kind (store_of fx) Restored with
      | [ e ] ->
          Alcotest.(check (option string))
            "detail"
            (Some ("created " ^ in_work fx "a/b"))
            e.event.detail
      | _ -> Alcotest.fail "expected one restored event")

let test_restore_by_path_works_when_parents_are_gone () =
  with_fixture (fun fx ->
      let src = in_work fx "x/y/z.txt" in
      ignore (discard ~root:fx.root ~op:op_a ~item:(item 1) ~src (File "z"));
      let r = restore fx [ "x/y/z.txt" ] in
      check_code "exit" Ok r;
      Alcotest.(check string) "file back" "z" (T.read_file src);
      Alcotest.check strings "output"
        [ "restored x/y/z.txt (created x, x/y)" ]
        r.err)

let test_every_missing_parent_is_listed () =
  with_fixture (fun fx ->
      let src = in_work fx "x/y/z.txt" in
      ignore (discard ~root:fx.root ~op:op_a ~item:(item 1) ~src (File "z"));
      let r = restore fx [ "0001" ] in
      check_code "exit" Ok r;
      Alcotest.check strings "output"
        [ "restored x/y/z.txt (created x, x/y)" ]
        r.err)

let test_vanished_item_reports_expired_and_logs_it () =
  with_fixture (fun fx ->
      let src = in_work fx "gone.txt" in
      let dest =
        discard ~root:fx.root ~op:op_a ~item:(item 1) ~src (File "g")
      in
      Unix.unlink dest;
      let r = restore fx [ "0001" ] in
      check_code "exit" Failed r;
      Alcotest.check strings "output"
        [
          "-- CANNOT RESTORE";
          "";
          "'gone.txt' is no longer in the graveyard, so there is nothing to \
           restore.";
          "";
        ]
        r.err;
      Alcotest.(check bool) "nothing created" false (T.exists src);
      Alcotest.(check int)
        "observed_expired logged" 1
        (List.length (events_of_kind (store_of fx) Observed_expired));
      Alcotest.(check int)
        "no restore event" 0
        (List.length (events_of_kind (store_of fx) Restored));
      ignore (restore fx [ "0001" ]);
      Alcotest.(check int)
        "logged once" 1
        (List.length (events_of_kind (store_of fx) Observed_expired)))

let test_already_restored_item_is_reported_and_not_logged_again () =
  with_fixture (fun fx ->
      ignore
        (discard ~root:fx.root ~op:op_a ~item:(item 1)
           ~src:(in_work fx "once.txt") (File "1"));
      check_code "first" Ok (restore fx [ "0001" ]);
      let before = kinds (store_of fx) in
      let r = restore fx [ "0001" ] in
      check_code "exit" Failed r;
      Alcotest.check strings "output"
        [ "-- CANNOT RESTORE"; ""; "'once.txt' was already restored."; "" ]
        r.err;
      Alcotest.(check bool) "log unchanged" true (before = kinds (store_of fx)))

let test_same_item_named_twice_restores_once_and_reports_the_race () =
  with_fixture (fun fx ->
      ignore
        (discard ~root:fx.root ~op:op_a ~item:(item 1)
           ~src:(in_work fx "twice.txt") (File "t"));
      let r = restore fx [ "0001"; "0001" ] in
      check_code "exit" Failed r;
      Alcotest.check strings "output"
        [
          "restored twice.txt";
          "-- CANNOT RESTORE";
          "";
          "'twice.txt' was already restored.";
          "";
        ]
        r.err;
      Alcotest.(check string)
        "content" "t"
        (T.read_file (in_work fx "twice.txt"));
      Alcotest.(check bool)
        "no stray sibling" false
        (T.exists (in_work fx "twice.txt.restored-0001000"));
      Alcotest.(check int)
        "one restored event" 1
        (List.length (events_of_kind (store_of fx) Restored)))

let test_purged_item_is_reported_as_purged () =
  with_fixture (fun fx ->
      let dest =
        discard ~root:fx.root ~op:op_a ~item:(item 1) ~src:(in_work fx "p.txt")
          (File "p")
      in
      Unix.unlink dest;
      write_event (store_of fx)
        {
          ts = now;
          op_id = id op_b;
          item_id = Some (id (item 1));
          kind = Purged;
          src = None;
          dest = None;
          actor = "user";
          cwd = fx.work;
          argv = "ddf purge";
          detail = None;
        };
      let r = restore fx [ "0001" ] in
      check_code "exit" Failed r;
      Alcotest.check strings "output"
        [
          "-- CANNOT RESTORE";
          "";
          "'p.txt' was purged, so there is nothing to restore.";
          "";
        ]
        r.err)

let test_restoring_an_op_with_no_restorable_items_explains_each () =
  with_fixture (fun fx ->
      ignore
        (discard ~root:fx.root ~op:op_a ~item:(item 1) ~src:(in_work fx "p.txt")
           (File "p"));
      check_code "first" Ok (restore fx [ "aaaa" ]);
      let r = restore fx [ "aaaa" ] in
      check_code "exit" Failed r;
      Alcotest.check strings "output"
        [ "-- CANNOT RESTORE"; ""; "'p.txt' was already restored."; "" ]
        r.err)

let test_restore_across_two_stores_logs_to_each_item_store () =
  T.with_tmp_dir (fun dir ->
      let work = Filename.concat dir "work" in
      let local_root = Filename.concat work ".ddf" in
      let global_root = Filename.concat dir "xdg/ddf" in
      T.mkdir_p local_root;
      ignore
        (discard ~store_kind:Local ~root:local_root ~op:op_a ~item:(item 1)
           ~src:(Filename.concat work "local.txt")
           (File "l"));
      ignore
        (discard ~store_kind:Global ~root:global_root ~op:op_b ~item:(item 2)
           ~src:(Filename.concat work "global.txt")
           (File "g"));
      let r =
        run_with
          ~env:[ ("XDG_DATA_HOME", Filename.concat dir "xdg") ]
          ~argv:[ "ddf"; "restore"; "0001"; "0002" ]
          ~cwd:work ~home:dir
          (fun ctx -> Cmd_restore.restore ctx [ "0001"; "0002" ])
      in
      check_code "exit" Ok r;
      Alcotest.(check string)
        "local file" "l"
        (T.read_file (Filename.concat work "local.txt"));
      Alcotest.(check string)
        "global file" "g"
        (T.read_file (Filename.concat work "global.txt"));
      let restored_items root kind =
        events_of_kind (Store.of_root kind root) Restored
        |> List.map (fun (e : Events.t) ->
               Option.map Ids.to_string e.event.item_id)
      in
      Alcotest.(check (list (option string)))
        "local store"
        [ Some (item 1) ]
        (restored_items local_root Local);
      Alcotest.(check (list (option string)))
        "global store"
        [ Some (item 2) ]
        (restored_items global_root Global))

let test_restore_events_carry_actor_cwd_and_a_fresh_op () =
  with_fixture (fun fx ->
      ignore
        (discard ~root:fx.root ~op:op_a ~item:(item 1) ~src:(in_work fx "f.txt")
           (File "f"));
      ignore (restore fx [ "f.txt" ]);
      match events_of_kind (store_of fx) Restored with
      | [ e ] ->
          Alcotest.(check string) "argv" "ddf restore f.txt" e.event.argv;
          Alcotest.(check string) "cwd" fx.work e.event.cwd;
          Alcotest.(check bool)
            "own op id" true
            (Ids.to_string e.event.op_id <> op_a)
      | _ -> Alcotest.fail "expected one restored event")

module G = QCheck2.Gen

type node = F of string * int | D of (string * node) list | L of string

let names = [ "a"; "b"; "dist"; "node_modules"; "x y" ]

let distinct_children gen =
  G.(
    map
      (List.sort_uniq (fun (a, _) (b, _) -> compare a b))
      (list_size (int_range 0 3) (pair (oneof_list names) gen)))

let node_gen =
  G.(
    sized_size (int_bound 2)
    @@ fix (fun self depth ->
           let leaf =
             [
               map2
                 (fun c p -> F (c, p))
                 (string_size (int_range 0 20))
                 (oneof_list [ 0o600; 0o644; 0o755 ]);
               map
                 (fun t -> L t)
                 (oneof_list [ "a"; "../elsewhere"; "/nonexistent" ]);
             ]
           in
           if depth = 0 then oneof (return (D []) :: leaf)
           else
             oneof
               (map (fun c -> D c) (distinct_children (self (depth - 1)))
               :: leaf)))

let rec build path = function
  | F (contents, perm) ->
      T.write_file path contents;
      Unix.chmod path perm
  | D children ->
      T.mkdir_p path;
      List.iter (fun (n, c) -> build (Filename.concat path n) c) children
  | L target -> Unix.symlink target path

let rec snapshot path =
  match (Unix.lstat path).st_kind with
  | S_LNK -> L (Unix.readlink path)
  | S_DIR ->
      D
        (Sys.readdir path |> Array.to_list |> List.sort compare
        |> List.map (fun n -> (n, snapshot (Filename.concat path n))))
  | _ -> F (T.read_file path, (Unix.lstat path).st_perm)

let rec print_node = function
  | F (c, p) -> Printf.sprintf "F(%S,%o)" c p
  | L t -> Printf.sprintf "L(%S)" t
  | D cs ->
      "D["
      ^ String.concat "; "
          (List.map (fun (n, c) -> Printf.sprintf "%S:%s" n (print_node c)) cs)
      ^ "]"

let tops_gen =
  G.(
    map
      (List.sort_uniq (fun (a, _) (b, _) -> compare a b))
      (list_size (int_range 1 3) (pair (oneof_list names) node_gen)))

let discard_then_undo_restores_any_tree =
  Test_support.qcheck ~count:60 "discard then undo restores any tree exactly"
    tops_gen
    ~print:(fun tops ->
      String.concat "\n"
        (List.map (fun (n, c) -> Printf.sprintf "%S: %s" n (print_node c)) tops))
    (fun tops ->
      with_fixture (fun fx ->
          List.iter (fun (n, c) -> build (in_work fx n) c) tops;
          let before = snapshot fx.work in
          let args = List.map fst tops in
          let discarded =
            run_with ~env:fx.env ~argv:("ddf" :: args) ~cwd:fx.work ~home:fx.dir
              (fun ctx ->
                Cmd_discard.run ctx ~interactive:false ~yolo:false args)
          in
          let emptied = snapshot fx.work = D [] in
          let undone = undo fx in
          discarded.code = Ok && emptied && undone.code = Ok
          && snapshot fx.work = before
          && Sys.readdir (Filename.concat fx.root "graveyard") = [||]))

let () =
  Alcotest.run "Restore"
    [
      ( "undo",
        [
          Alcotest.test_case "restores every item of the newest op in scope"
            `Quick test_undo_restores_every_item_of_the_newest_op_in_scope;
          Alcotest.test_case "a second undo walks to the previous op" `Quick
            test_second_undo_walks_to_the_previous_op;
          Alcotest.test_case "ignores ops outside cwd unless anywhere" `Quick
            test_undo_ignores_ops_outside_cwd_unless_anywhere;
          Alcotest.test_case "nothing to undo exits 1 with the message" `Quick
            test_undo_with_nothing_to_undo_exits_1_with_the_message;
          Alcotest.test_case "by op id prefix restores that op" `Quick
            test_undo_by_op_id_prefix_restores_that_op;
          Alcotest.test_case "by item id prefix restores that item" `Quick
            test_undo_by_item_id_prefix_restores_that_item;
        ] );
      ( "targets",
        [
          Alcotest.test_case "by path picks the newest of two copies" `Quick
            test_restore_by_path_picks_the_newest_of_two_copies;
          Alcotest.test_case "ambiguous prefix lists candidates and exits 1"
            `Quick test_ambiguous_prefix_lists_candidates_and_exits_1;
          Alcotest.test_case "unknown target exits 1" `Quick
            test_unknown_target_exits_1;
        ] );
      ( "restore rules",
        [
          Alcotest.test_case "conflict restores to a sibling and logs it" `Quick
            test_conflict_restores_to_a_sibling_and_logs_it;
          Alcotest.test_case "an empty directory at the original path is kept"
            `Quick test_empty_dir_at_the_original_path_is_kept;
          Alcotest.test_case
            "a failure keeps other items and logs restore_failed" `Quick
            test_failure_keeps_other_items_and_logs_restore_failed;
          Alcotest.test_case "missing parents are created and reported" `Quick
            test_missing_parents_are_created_and_reported;
          Alcotest.test_case "restore by path works when parents are gone"
            `Quick test_restore_by_path_works_when_parents_are_gone;
          Alcotest.test_case "every missing parent is listed" `Quick
            test_every_missing_parent_is_listed;
          Alcotest.test_case "a vanished item reports expired and logs it"
            `Quick test_vanished_item_reports_expired_and_logs_it;
          Alcotest.test_case "an already restored item is not logged again"
            `Quick test_already_restored_item_is_reported_and_not_logged_again;
          Alcotest.test_case
            "an item named twice restores once and reports the race" `Quick
            test_same_item_named_twice_restores_once_and_reports_the_race;
          Alcotest.test_case "a purged item is reported as purged" `Quick
            test_purged_item_is_reported_as_purged;
          Alcotest.test_case "an op with nothing restorable explains each item"
            `Quick test_restoring_an_op_with_no_restorable_items_explains_each;
          Alcotest.test_case "across two stores logs to each item's store"
            `Quick test_restore_across_two_stores_logs_to_each_item_store;
          Alcotest.test_case "events carry argv, cwd and a fresh op id" `Quick
            test_restore_events_carry_actor_cwd_and_a_fresh_op;
        ] );
      ("round trip", [ discard_then_undo_restores_any_tree ]);
    ]
