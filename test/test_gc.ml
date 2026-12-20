open Ddf
module Ts = Test_support

let holder_var = "DDF_TEST_LOCK_HOLDER"
let test_exe = Unix.realpath Sys.executable_name

let () =
  match Sys.getenv_opt holder_var with
  | None -> ()
  | Some path ->
      let fd = Unix.openfile path [ O_RDWR; O_CREAT ] 0o600 in
      Unix.lockf fd F_LOCK 0;
      print_string "locked\n";
      flush stdout;
      ignore (In_channel.input_all stdin);
      exit 0

let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected: %s" e
let day = 86_400.
let now0 = 1_700_000_000.
let after_retention = now0 +. Gc.retention +. 1.
let id n = Option.get (Ids.of_string (Printf.sprintf "%016x" n))
let op_id k = id (0x1000 + k)

let with_store f =
  Ts.with_tmp_dir (fun dir ->
      let store = Store.of_root Store.Env (Filename.concat dir "store") in
      Ts.mkdir_p (Ddf.Paths.to_string store.graveyard);
      f dir store)

let ctx_for ?(now = now0) dir (store : Store.t) =
  fst
    (Ts.ctx
       ~env:[ ("DDF_HOME", Ddf.Paths.to_string store.root) ]
       ~now ~cwd:dir ~home:dir ())

let events (store : Store.t) = ok (Events.read store.db)

let of_kind kind store =
  List.filter (fun (e : Events.t) -> e.event.kind = kind) (events store)

let record (store : Store.t) drafts =
  ok
    (Events.with_db store.db (fun db ->
         List.iter (fun d -> ok (Events.append db d)) drafts))

let draft ?(op = 1) ?item ?src ?dest ?detail ~ts kind : Events.draft =
  {
    ts;
    op_id = op_id op;
    item_id = Option.map id item;
    kind;
    src;
    dest;
    cwd = "/work";
    argv = "ddf x";
    detail;
  }

let item_dir (store : Store.t) n =
  Filename.concat (Ddf.Paths.to_string store.graveyard) (Ids.to_string (id n))

let plant ?(op = 1) ?(name = "payload") ~ts store n =
  let dest = Filename.concat (item_dir store n) name in
  Ts.write_file (Filename.concat dest "top.txt") "top";
  Ts.write_file (Filename.concat dest "sub/deeper/leaf.txt") "leaf";
  record store [ draft ~op ~item:n ~src:("/work/" ^ name) ~dest ~ts Discarded ];
  dest

let item_record ~dest n : Ledger.item =
  {
    item_id = id n;
    op_id = op_id 1;
    src = Ts.path "/work/payload";
    dest = Ts.path dest;
    discarded_at = now0;
    argv = "ddf x";
    status = Restorable;
  }

let result_t = Alcotest.(result int string)
let check_bool = Alcotest.(check bool)

let check_exists label expected path =
  check_bool label expected (Ts.exists path)

let plant_outside dir =
  let outside = Filename.concat dir "outside" in
  Ts.write_file (Filename.concat outside "secret.txt") "keep me";
  Ts.write_file (Filename.concat outside "nested/deep.txt") "keep me too";
  outside

let expired_item_is_deleted_whole_and_logged () =
  with_store (fun dir store ->
      let dest = plant ~ts:now0 store 1 in
      let ctx = ctx_for ~now:after_retention dir store in
      Alcotest.check result_t "one purged" (Ok 1) (Gc.run_expired ctx store);
      check_exists "item directory removed" false (item_dir store 1);
      match of_kind Purged store with
      | [ e ] ->
          Alcotest.(check (option string))
            "item"
            (Some (Ids.to_string (id 1)))
            (Option.map Ids.to_string e.event.item_id);
          Alcotest.(check (option string)) "dest" (Some dest) e.event.dest;
          Alcotest.(check (option string))
            "src" (Some "/work/payload") e.event.src;
          Alcotest.(check (option string)) "no detail" None e.event.detail
      | l -> Alcotest.failf "expected one purged event, got %d" (List.length l))

let item_is_kept_one_second_before_retention_and_purged_at_it () =
  with_store (fun dir store ->
      ignore (plant ~op:1 ~ts:now0 store 1);
      let just_before = ctx_for ~now:(now0 +. Gc.retention -. 1.) dir store in
      Alcotest.check result_t "nothing purged" (Ok 0)
        (Gc.run_expired just_before store);
      check_exists "kept" true (item_dir store 1);
      let exactly = ctx_for ~now:(now0 +. Gc.retention) dir store in
      Alcotest.check result_t "purged" (Ok 1) (Gc.run_expired exactly store);
      check_exists "removed" false (item_dir store 1))

let young_item_survives_while_old_one_is_purged () =
  with_store (fun dir store ->
      ignore (plant ~op:1 ~ts:now0 store 1);
      ignore (plant ~op:2 ~ts:(now0 +. (2. *. day)) store 2);
      let ctx = ctx_for ~now:(now0 +. (3. *. day) +. 5.) dir store in
      Alcotest.check result_t "one purged" (Ok 1) (Gc.run_expired ctx store);
      check_exists "old removed" false (item_dir store 1);
      check_exists "young kept" true (item_dir store 2))

let symlinks_inside_an_item_are_removed_not_followed () =
  with_store (fun dir store ->
      let outside = plant_outside dir in
      let dest = plant ~ts:now0 store 1 in
      Unix.symlink outside (Filename.concat dest "link-to-dir");
      Unix.symlink
        (Filename.concat outside "secret.txt")
        (Filename.concat dest "sub/link-to-file");
      Unix.symlink "/nonexistent/target" (Filename.concat dest "dangling");
      let ctx = ctx_for ~now:after_retention dir store in
      Alcotest.check result_t "purged" (Ok 1) (Gc.run_expired ctx store);
      check_exists "item removed" false (item_dir store 1);
      check_exists "linked directory survives" true
        (Filename.concat outside "nested/deep.txt");
      check_exists "linked file survives" true
        (Filename.concat outside "secret.txt"))

let an_item_that_is_itself_a_symlink_leaves_its_target () =
  with_store (fun dir store ->
      let outside = plant_outside dir in
      let dest = Filename.concat (item_dir store 1) "payload" in
      Ts.mkdir_p (item_dir store 1);
      Unix.symlink outside dest;
      record store
        [ draft ~item:1 ~src:"/work/payload" ~dest ~ts:now0 Discarded ];
      let ctx = ctx_for ~now:after_retention dir store in
      Alcotest.check result_t "purged" (Ok 1) (Gc.run_expired ctx store);
      check_exists "link removed" false (item_dir store 1);
      check_exists "target survives" true
        (Filename.concat outside "nested/deep.txt"))

let directories_without_permissions_are_still_removed () =
  with_store (fun dir store ->
      let dest = plant ~ts:now0 store 1 in
      Unix.chmod (Filename.concat dest "sub/deeper") 0o000;
      Unix.chmod (Filename.concat dest "sub") 0o555;
      let ctx = ctx_for ~now:after_retention dir store in
      Alcotest.check result_t "purged" (Ok 1) (Gc.run_expired ctx store);
      check_exists "item removed" false (item_dir store 1))

let dest_outside_the_graveyard_is_refused () =
  with_store (fun dir store ->
      let outside = plant_outside dir in
      let victim = Filename.concat outside "secret.txt" in
      let own_dest = plant ~ts:now0 store 1 in
      let graveyard_dir n = item_dir store n in
      let crafted =
        [
          ("outside the graveyard", victim);
          ("another item's directory", Filename.concat (graveyard_dir 7) "x");
          ("the item directory itself", graveyard_dir 1);
          ("a dot-dot basename", Filename.concat (graveyard_dir 1) "..");
          ( "dot-dot escape",
            String.concat "/" [ graveyard_dir 1; ".."; ".."; "outside" ] );
          ("a nested path", Filename.concat own_dest "sub");
          ("a trailing slash", own_dest ^ "/");
          ("the graveyard", Ddf.Paths.to_string store.graveyard);
        ]
      in
      let ctx = ctx_for ~now:after_retention dir store in
      List.iter
        (fun (label, dest) ->
          match Ddf.Paths.of_string dest with
          | None -> ()
          | Some _ -> (
              match Gc.purge_items ctx store [ item_record ~dest 1 ] with
              | [ (_, Error _) ] -> ()
              | _ -> Alcotest.failf "%s: expected a refusal" label))
        crafted;
      check_exists "outside file kept" true victim;
      check_exists "outside tree kept" true
        (Filename.concat outside "nested/deep.txt");
      check_exists "the item itself kept" true
        (Filename.concat own_dest "sub/deeper/leaf.txt");
      Alcotest.(check int)
        "nothing logged" 0
        (List.length (of_kind Purged store)))

let gc_refuses_a_crafted_event_and_still_purges_the_rest () =
  with_store (fun dir store ->
      let outside = plant_outside dir in
      let victim = Filename.concat outside "secret.txt" in
      record store
        [ draft ~op:1 ~item:1 ~src:"/work/x" ~dest:victim ~ts:now0 Discarded ];
      ignore (plant ~op:2 ~ts:now0 store 2);
      let ctx = ctx_for ~now:after_retention dir store in
      (match Gc.run_expired ctx store with
      | Error _ -> ()
      | Ok n -> Alcotest.failf "expected a failure report, got Ok %d" n);
      check_exists "victim kept" true victim;
      check_exists "legitimate item purged" false (item_dir store 2);
      Alcotest.(check int)
        "one purged event" 1
        (List.length (of_kind Purged store));
      Alcotest.(check int)
        "gc_ran still logged" 1
        (List.length (of_kind Gc_ran store)))

let purge_items_continues_after_a_failure_and_keeps_order () =
  with_store (fun dir store ->
      let outside = plant_outside dir in
      let good_a = plant ~op:1 ~ts:now0 store 1 in
      let good_b = plant ~op:1 ~ts:now0 store 3 in
      let bad = item_record ~dest:(Filename.concat outside "secret.txt") 2 in
      let ctx = ctx_for dir store in
      let results =
        Gc.purge_items ctx store
          [ item_record ~dest:good_a 1; bad; item_record ~dest:good_b 3 ]
      in
      Alcotest.(check (list bool))
        "per-item outcomes in input order" [ true; false; true ]
        (List.map (fun (_, r) -> Result.is_ok r) results);
      Alcotest.(check (list string))
        "items returned in input order"
        (List.map Ids.to_string [ id 1; id 2; id 3 ])
        (List.map
           (fun ((i : Ledger.item), _) -> Ids.to_string i.item_id)
           results);
      check_exists "first purged" false (item_dir store 1);
      check_exists "third purged" false (item_dir store 3);
      check_exists "outside kept" true (Filename.concat outside "secret.txt"))

let purge_items_writes_one_fresh_op_id_to_every_event () =
  with_store (fun dir store ->
      let dest_a = plant ~ts:now0 store 1 and dest_b = plant ~ts:now0 store 2 in
      let ctx = ctx_for dir store in
      let results =
        Gc.purge_items ctx store
          [ item_record ~dest:dest_a 1; item_record ~dest:dest_b 2 ]
      in
      Alcotest.(check bool)
        "both purged" true
        (List.for_all (fun (_, r) -> Result.is_ok r) results);
      match of_kind Purged store with
      | [ ea; eb ] ->
          Alcotest.(check (list (option string)))
            "one event per item"
            [ Some (Ids.to_string (id 1)); Some (Ids.to_string (id 2)) ]
            (List.map
               (fun (e : Events.t) -> Option.map Ids.to_string e.event.item_id)
               [ ea; eb ]);
          Alcotest.(check string)
            "shared op id"
            (Ids.to_string ea.event.op_id)
            (Ids.to_string eb.event.op_id);
          Alcotest.(check bool) "fresh op id" true (ea.event.op_id <> op_id 1)
      | l -> Alcotest.failf "expected two events, got %d" (List.length l))

let purge_items_creates_a_private_purging_directory () =
  with_store (fun dir store ->
      let dest = plant ~ts:now0 store 1 in
      let ctx = ctx_for dir store in
      ignore (Gc.purge_items ctx store [ item_record ~dest 1 ]);
      let purging =
        Filename.concat (Ddf.Paths.to_string store.graveyard) ".purging"
      in
      Alcotest.(check int)
        "mode 0700" 0o700
        ((Unix.lstat purging).st_perm land 0o777);
      Alcotest.(check (array string)) "emptied" [||] (Sys.readdir purging))

let purged_item_has_purged_status_in_the_ledger () =
  with_store (fun dir store ->
      ignore (plant ~ts:now0 store 1);
      let ctx = ctx_for ~now:after_retention dir store in
      ignore (Gc.run_expired ctx store);
      match Ledger.find (Ledger.load ctx store) (id 1) with
      | Some item -> check_bool "purged" true (item.status = Purged)
      | None -> Alcotest.fail "expected the item")

let leftover_purging_tree_is_deleted_by_the_next_pass () =
  with_store (fun dir store ->
      let outside = plant_outside dir in
      let dest = plant ~ts:now0 store 1 in
      record store [ draft ~item:1 ~src:"/work/payload" ~dest ~ts:now0 Purged ];
      let purging =
        Filename.concat (Ddf.Paths.to_string store.graveyard) ".purging"
      in
      Ts.mkdir_p purging;
      let claimed = Filename.concat purging (Ids.to_string (id 1)) in
      Unix.rename (item_dir store 1) claimed;
      Unix.symlink outside (Filename.concat claimed "payload/escape");
      Ts.write_file (Filename.concat purging "stray/file.txt") "x";
      let ctx = ctx_for dir store in
      Alcotest.check result_t "leftovers are not counted" (Ok 0)
        (Gc.run_expired ctx store);
      check_exists "claimed tree gone" false claimed;
      check_exists "stray entry gone" false (Filename.concat purging "stray");
      check_exists "link target kept" true
        (Filename.concat outside "nested/deep.txt"))

let purging_directory_that_is_a_symlink_is_never_followed () =
  with_store (fun dir store ->
      let outside = plant_outside dir in
      Unix.symlink outside
        (Filename.concat (Ddf.Paths.to_string store.graveyard) ".purging");
      let dest = plant ~ts:now0 store 1 in
      let ctx = ctx_for ~now:after_retention dir store in
      (match Gc.purge_items ctx store [ item_record ~dest 1 ] with
      | [ (_, Error _) ] -> ()
      | _ -> Alcotest.fail "expected a refusal");
      (match Gc.run_expired ctx store with
      | Error _ -> ()
      | Ok n -> Alcotest.failf "expected a failure report, got Ok %d" n);
      check_exists "outside file kept" true
        (Filename.concat outside "secret.txt");
      check_exists "outside tree kept" true
        (Filename.concat outside "nested/deep.txt");
      check_exists "item kept" true (Filename.concat dest "top.txt"))

let make_orphan store n =
  Ts.write_file (Filename.concat (item_dir store n) "payload/x.txt") "orphan"

let orphan_older_than_retention_is_purged_as_orphan () =
  with_store (fun dir store ->
      make_orphan store 5;
      let ctx = ctx_for ~now:(Unix.gettimeofday () +. (4. *. day)) dir store in
      Alcotest.check result_t "one purged" (Ok 1) (Gc.run_expired ctx store);
      check_exists "orphan removed" false (item_dir store 5);
      match of_kind Purged store with
      | [ e ] ->
          Alcotest.(check (option string))
            "orphan detail" (Some "orphan") e.event.detail;
          Alcotest.(check (option string))
            "item id"
            (Some (Ids.to_string (id 5)))
            (Option.map Ids.to_string e.event.item_id);
          Alcotest.(check (option string)) "no src" None e.event.src;
          Alcotest.(check (option string))
            "dest"
            (Some (item_dir store 5))
            e.event.dest
      | l -> Alcotest.failf "expected one purged event, got %d" (List.length l))

let orphan_follows_the_ctime_boundary () =
  with_store (fun dir store ->
      make_orphan store 5;
      let ctime = (Unix.lstat (item_dir store 5)).st_ctime in
      let before = ctx_for ~now:(ctime +. Gc.retention -. 1.) dir store in
      Alcotest.check result_t "kept" (Ok 0) (Gc.run_expired before store);
      check_exists "orphan kept" true (item_dir store 5);
      let at = ctx_for ~now:(ctime +. Gc.retention) dir store in
      Alcotest.check result_t "purged" (Ok 1) (Gc.run_expired at store);
      check_exists "orphan removed" false (item_dir store 5))

let fresh_orphan_is_kept () =
  with_store (fun dir store ->
      make_orphan store 5;
      let ctx = ctx_for ~now:(Unix.gettimeofday ()) dir store in
      Alcotest.check result_t "nothing purged" (Ok 0) (Gc.run_expired ctx store);
      check_exists "orphan kept" true (item_dir store 5);
      Alcotest.(check int)
        "nothing logged" 0
        (List.length (of_kind Purged store)))

let entries_that_are_not_orphans_are_kept_however_old () =
  with_store (fun dir store ->
      let keep rel =
        let path = Filename.concat (Ddf.Paths.to_string store.graveyard) rel in
        Ts.write_file (Filename.concat path "file.txt") "keep";
        path
      in
      let kept =
        [
          keep "not-an-id";
          keep "abcdef012345678";
          keep "ABCDEF0123456789";
          keep "0123456789abcdef0";
          keep ".hidden";
        ]
      in
      let restored_dir = item_dir store 9 in
      Ts.mkdir_p restored_dir;
      record store
        [
          draft ~op:1 ~item:9 ~src:"/work/a"
            ~dest:(Filename.concat restored_dir "a")
            ~ts:now0 Discarded;
          draft ~op:2 ~item:9 ~src:"/work/a"
            ~dest:(Filename.concat restored_dir "a")
            ~ts:now0 Restored;
        ];
      let ctx = ctx_for ~now:(Unix.gettimeofday () +. (30. *. day)) dir store in
      Alcotest.check result_t "nothing purged" (Ok 0) (Gc.run_expired ctx store);
      List.iter (check_exists "kept" true) (restored_dir :: kept))

let gc_ran_is_the_last_event_and_shares_the_pass_op_id () =
  with_store (fun dir store ->
      ignore (plant ~op:1 ~ts:now0 store 1);
      ignore (plant ~op:1 ~ts:now0 store 2);
      let ctx = ctx_for ~now:after_retention dir store in
      ignore (Gc.run_expired ctx store);
      let all = events store in
      let last = List.nth all (List.length all - 1) in
      check_bool "last is gc_ran" true (last.event.kind = Gc_ran);
      Alcotest.(check (option string))
        "gc_ran has no item" None
        (Option.map Ids.to_string last.event.item_id);
      Alcotest.(check (float 0.)) "gc_ran time" after_retention last.event.ts;
      let pass_ops =
        List.filter
          (fun (e : Events.t) -> e.event.kind = Purged || e.event.kind = Gc_ran)
          all
        |> List.map (fun (e : Events.t) -> Ids.to_string e.event.op_id)
        |> List.sort_uniq compare
      in
      Alcotest.(check int) "one op id for the pass" 1 (List.length pass_ops);
      (* A pass is its own process, so the next one gets its own context. *)
      let ctx = ctx_for ~now:after_retention dir store in
      ignore (Gc.run_expired ctx store);
      let second =
        List.filter (fun (e : Events.t) -> e.event.kind = Gc_ran) (events store)
        |> List.map (fun (e : Events.t) -> Ids.to_string e.event.op_id)
        |> List.sort_uniq compare
      in
      Alcotest.(check int) "each pass has its own op id" 2 (List.length second);
      Alcotest.check result_t "second pass finds nothing" (Ok 0)
        (Gc.run_expired ctx store))

let pass_over_an_empty_graveyard_still_logs_gc_ran () =
  with_store (fun dir store ->
      let ctx = ctx_for dir store in
      Alcotest.check result_t "nothing purged" (Ok 0) (Gc.run_expired ctx store);
      Alcotest.(check (list string))
        "only gc_ran" [ "gc_ran" ]
        (List.map
           (fun (e : Events.t) -> Events.kind_to_string e.event.kind)
           (events store));
      Alcotest.(check (option (float 0.)))
        "last_gc" (Some now0)
        (ok (Result.join (Events.with_db store.db Events.last_gc))))

let missing_graveyard_is_a_quiet_no_op () =
  Ts.with_tmp_dir (fun dir ->
      let store = Store.of_root Store.Env (Filename.concat dir "never-used") in
      let ctx = ctx_for dir store in
      Alcotest.check result_t "nothing purged" (Ok 0) (Gc.run_expired ctx store);
      check_exists "store not created" false (Ddf.Paths.to_string store.root))

let with_lock_holder lock_path f =
  let in_r, in_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let env =
    Array.append [| holder_var ^ "=" ^ lock_path |] (Unix.environment ())
  in
  let pid =
    Unix.create_process_env test_exe [| test_exe |] env in_r out_w Unix.stderr
  in
  Unix.close in_r;
  Unix.close out_w;
  let released = ref false in
  let release () =
    if not !released then (
      released := true;
      Unix.close in_w;
      ignore (Unix.waitpid [] pid))
  in
  let ic = Unix.in_channel_of_descr out_r in
  Fun.protect
    ~finally:(fun () ->
      release ();
      close_in ic)
    (fun () ->
      Alcotest.(check string) "holder ready" "locked" (input_line ic);
      f release)

let pass_returns_at_once_while_another_process_holds_the_lock () =
  with_store (fun dir store ->
      ignore (plant ~ts:now0 store 1);
      let lock =
        Filename.concat (Ddf.Paths.to_string store.graveyard) ".gc.lock"
      in
      let ctx = ctx_for ~now:after_retention dir store in
      with_lock_holder lock (fun release ->
          Alcotest.check result_t "locked out" (Ok 0) (Gc.run_expired ctx store);
          check_exists "item untouched" true (item_dir store 1);
          Alcotest.(check int)
            "no events from the blocked pass" 0
            (List.length (of_kind Gc_ran store));
          release ();
          Alcotest.check result_t "runs once released" (Ok 1)
            (Gc.run_expired ctx store);
          check_exists "item purged" false (item_dir store 1)))

let spawn_script dir =
  let script = Filename.concat dir "fake-ddf" in
  Ts.write_file script
    "#!/bin/sh\n\
     printf '%s\\n' \"$#\" \"$DDF_GC\" \"$DDF_HOME\" \"$(pwd -P)\" > \
     \"$DDF_HOME/marker.tmp\"\n\
     mv \"$DDF_HOME/marker.tmp\" \"$DDF_HOME/marker\"\n";
  Unix.chmod script 0o755;
  script

let wait_for path =
  let deadline = Unix.gettimeofday () +. 10. in
  let rec poll () =
    if Ts.exists path then true
    else if Unix.gettimeofday () > deadline then false
    else (
      Unix.sleepf 0.02;
      poll ())
  in
  poll ()

let spawn_store dir name =
  let store = Store.of_root Store.Env (Filename.concat dir name) in
  Ts.mkdir_p (Ddf.Paths.to_string store.root);
  store

let spawn_ctx dir store ~self_exe =
  fst
    (Ts.ctx
       ~env:[ ("DDF_HOME", Paths.to_string store.Store.root) ]
       ~now:now0 ~cwd:dir ~home:dir ~self_exe ())

let spawn_runs_self_exe_with_ddf_gc_and_the_store_as_ddf_home () =
  Ts.with_tmp_dir (fun dir ->
      let script = spawn_script dir in
      let fresh = spawn_store dir "fresh" and stale = spawn_store dir "stale" in
      record stale [ draft ~ts:(now0 -. (25. *. 3600.)) Gc_ran ];
      let previous = Sys.getenv_opt "DDF_HOME" in
      Unix.putenv "DDF_HOME" "/somewhere/else";
      Fun.protect
        ~finally:(fun () ->
          Unix.putenv "DDF_HOME" (Option.value previous ~default:""))
        (fun () ->
          List.iter
            (fun store ->
              Gc.maybe_spawn (spawn_ctx dir store ~self_exe:script) store;
              let marker =
                Filename.concat (Paths.to_string store.Store.root) "marker"
              in
              check_bool "marker written" true (wait_for marker);
              Alcotest.(check string)
                "no arguments, DDF_GC, DDF_HOME, and / as the working directory"
                (String.concat "\n"
                   [ "0"; "1"; Ddf.Paths.to_string store.root; "/"; "" ])
                (Ts.read_file marker))
            [ fresh; stale ]))

let spawn_is_skipped_after_a_recent_gc_ran () =
  Ts.with_tmp_dir (fun dir ->
      let script = spawn_script dir in
      let recent = spawn_store dir "recent" and due = spawn_store dir "due" in
      record recent [ draft ~ts:(now0 -. 3600.) Gc_ran ];
      Gc.maybe_spawn (spawn_ctx dir recent ~self_exe:script) recent;
      Gc.maybe_spawn (spawn_ctx dir due ~self_exe:script) due;
      check_bool "control store spawned" true
        (wait_for (Filename.concat (Paths.to_string due.root) "marker"));
      Unix.sleepf 0.3;
      check_exists "recent store did not spawn" false
        (Filename.concat (Paths.to_string recent.root) "marker"))

let spawn_reaps_its_child_and_survives_a_missing_executable () =
  Ts.with_tmp_dir (fun dir ->
      let store = spawn_store dir "s" in
      Gc.maybe_spawn (spawn_ctx dir store ~self_exe:"/nonexistent/ddf") store;
      (match Unix.waitpid [ WNOHANG ] (-1) with
      | exception Unix.Unix_error (ECHILD, _, _) -> ()
      | _ -> Alcotest.fail "a child of the caller is still unreaped");
      let unreadable = Store.of_root Store.Env "/nonexistent/store" in
      Gc.maybe_spawn
        (spawn_ctx dir unreadable ~self_exe:"/nonexistent/ddf")
        unreadable)

let main_with_ddf_gc_and_no_arguments_runs_one_silent_pass () =
  with_store (fun dir store ->
      ignore (plant ~ts:now0 store 1);
      let ctx, io =
        Ts.ctx
          ~env:[ ("DDF_HOME", Ddf.Paths.to_string store.root); ("DDF_GC", "1") ]
          ~now:after_retention ~cwd:dir ~home:dir ()
      in
      Alcotest.(check int) "exit 0" 0 (Cli.main ctx [| "ddf" |]);
      check_exists "expired item purged" false (item_dir store 1);
      Alcotest.(check int)
        "gc_ran logged" 1
        (List.length (of_kind Gc_ran store));
      Alcotest.(check (list string))
        "silent" []
        (Ts.lines io.out @ Ts.lines io.err))

let an_item_discarded_through_another_spelling_expires () =
  Ts.with_tmp_dir (fun dir ->
      Ts.write_file (Filename.concat dir "a") "a";
      let discard, _ =
        Ts.ctx
          ~env:[ ("DDF_HOME", "./s") ]
          ~now:now0 ~cwd:dir ~home:dir ~argv:[ "ddf"; "a" ] ()
      in
      ignore (Cmd_discard.run discard ~force:false [ "a" ]);
      let gc, _ =
        Ts.ctx
          ~env:[ ("DDF_HOME", "s") ]
          ~now:after_retention ~cwd:dir ~home:dir ()
      in
      Alcotest.check result_t "purged" (Ok 1)
        (Gc.run_expired gc (Store.resolve gc)))

(* One GC pass is one invocation, so every event it writes shares one op:
   the purge of a due item and the expiry it notices while loading. *)
let a_pass_writes_one_op () =
  with_store (fun dir store ->
      ignore (plant ~ts:now0 store 1);
      record store
        [
          draft ~op:2 ~item:2 ~src:"/work/gone"
            ~dest:(Filename.concat (item_dir store 2) "gone")
            ~ts:(now0 +. day) Discarded;
        ];
      let before = List.length (events store) in
      let ctx = ctx_for ~now:after_retention dir store in
      ignore (Gc.run_expired ctx store);
      let written = List.filteri (fun i _ -> i >= before) (events store) in
      Alcotest.(check (list string))
        "kinds written"
        [ "observed_expired"; "purged"; "gc_ran" ]
        (List.map
           (fun (e : Events.t) -> Events.kind_to_string e.event.kind)
           written);
      Alcotest.(check int)
        "distinct ops among them" 1
        (List.length
           (List.sort_uniq compare
              (List.map
                 (fun (e : Events.t) -> Ids.to_string e.event.op_id)
                 written))))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Test_support.run "Gc"
    [
      ( "expiry",
        [
          case "an expired item is deleted whole and logged purged"
            expired_item_is_deleted_whole_and_logged;
          case "an item is kept one second before retention and purged at it"
            item_is_kept_one_second_before_retention_and_purged_at_it;
          case "a young item survives while an old one is purged"
            young_item_survives_while_old_one_is_purged;
          case "a purged item has purged status in the ledger"
            purged_item_has_purged_status_in_the_ledger;
          case "an item discarded through another spelling expires"
            an_item_discarded_through_another_spelling_expires;
        ] );
      ( "safety",
        [
          case "symlinks inside an item are removed and never followed"
            symlinks_inside_an_item_are_removed_not_followed;
          case "an item that is itself a symlink leaves its target"
            an_item_that_is_itself_a_symlink_leaves_its_target;
          case "directories without permissions are still removed"
            directories_without_permissions_are_still_removed;
          case "a dest outside the graveyard is refused"
            dest_outside_the_graveyard_is_refused;
          case "gc refuses a crafted event and still purges the rest"
            gc_refuses_a_crafted_event_and_still_purges_the_rest;
          case "a purging directory that is a symlink is never followed"
            purging_directory_that_is_a_symlink_is_never_followed;
        ] );
      ( "purge_items",
        [
          case "continues after a failure and keeps input order"
            purge_items_continues_after_a_failure_and_keeps_order;
          case "writes one fresh op id to every event"
            purge_items_writes_one_fresh_op_id_to_every_event;
          case "creates a private purging directory"
            purge_items_creates_a_private_purging_directory;
        ] );
      ( "crash recovery",
        [
          case "a leftover purging tree is deleted by the next pass"
            leftover_purging_tree_is_deleted_by_the_next_pass;
        ] );
      ( "orphans",
        [
          case "an orphan older than retention is purged as an orphan"
            orphan_older_than_retention_is_purged_as_orphan;
          case "an orphan follows the ctime boundary"
            orphan_follows_the_ctime_boundary;
          case "a fresh orphan is kept" fresh_orphan_is_kept;
          case "entries that are not orphans are kept however old"
            entries_that_are_not_orphans_are_kept_however_old;
        ] );
      ( "pass",
        [
          Alcotest.test_case "a pass writes one op" `Quick a_pass_writes_one_op;
          case "gc_ran is the last event and shares the pass op id"
            gc_ran_is_the_last_event_and_shares_the_pass_op_id;
          case "a pass over an empty graveyard still logs gc_ran"
            pass_over_an_empty_graveyard_still_logs_gc_ran;
          case "a missing graveyard is a quiet no-op"
            missing_graveyard_is_a_quiet_no_op;
          case "a pass returns at once while another process holds the lock"
            pass_returns_at_once_while_another_process_holds_the_lock;
        ] );
      ( "maybe_spawn",
        [
          case "runs self_exe with DDF_GC=1 and the store as DDF_HOME"
            spawn_runs_self_exe_with_ddf_gc_and_the_store_as_ddf_home;
          case "is skipped after a recent gc_ran"
            spawn_is_skipped_after_a_recent_gc_ran;
          case "reaps its child and survives a missing executable"
            spawn_reaps_its_child_and_survives_a_missing_executable;
          case "DDF_GC with no arguments runs one silent pass"
            main_with_ddf_gc_and_no_arguments_runs_one_silent_pass;
        ] );
    ]
