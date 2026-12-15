open Lib

let hex s = Ids.of_string s |> Option.get

let id n =
  let digits = Printf.sprintf "%x" n in
  hex (digits ^ String.make (16 - String.length digits) '0')

let ids_t =
  Alcotest.testable
    (fun fmt i -> Format.pp_print_string fmt (Ids.to_string i))
    ( = )

let status_t =
  Alcotest.testable
    (fun fmt (s : Ledger.status) ->
      Format.pp_print_string fmt
        (match s with
        | Restorable -> "restorable"
        | Restored -> "restored"
        | Expired -> "expired"
        | Purged -> "purged"))
    ( = )

let store_at root = Store.of_root Store.Env root
let nowhere = store_at "/nonexistent/store"

let draft ?(ts = 1000.) ?(op = 1) ?item ?(kind = Events.Discarded) ?src ?dest
    ?(argv = "ddf x") () : Events.draft =
  {
    ts;
    op_id = id op;
    item_id = Option.map id item;
    kind;
    src;
    dest;
    actor = "user";
    cwd = "/work";
    argv;
    detail = None;
  }

let discarded ~seq ?(ts = 1000.) ?(op = 1) ?(item = 1) ?(src = "/work/a")
    ?(dest = "/g/a") ?argv () : Events.t =
  { seq; event = draft ~ts ~op ~item ~kind:Discarded ~src ~dest ?argv () }

let later ~seq ?(ts = 2000.) ?(op = 1) ?(item = 1) kind : Events.t =
  { seq; event = draft ~ts ~op ~item ~kind () }

let project events = Ledger.project nowhere events
let item_ids items = List.map (fun (i : Ledger.item) -> i.item_id) items

let statuses items =
  List.map (fun (i : Ledger.item) -> (i.item_id, i.status)) items

let single_status events =
  match project events with
  | [ item ] -> item.status
  | items -> Alcotest.failf "expected one item, got %d" (List.length items)

let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected: %s" e

let write_events (store : Store.t) drafts =
  Test_support.mkdir_p store.root;
  ok
    (Events.with_db store.db (fun db ->
         List.iter (fun d -> ok (Events.append db d)) drafts))

let read_events (store : Store.t) = ok (Events.with_db store.db Events.all)
let kinds_of events = List.map (fun (e : Events.t) -> e.event.kind) events

let count_kind kind events =
  List.length (List.filter (fun k -> k = kind) (kinds_of events))

let make_ctx ?env ?argv ~now dir =
  Test_support.ctx ?env ?argv ~now ~cwd:dir ~home:dir ()

let with_stores names f =
  Test_support.with_tmp_dir (fun dir ->
      let stores = List.map (fun n -> store_at (Filename.concat dir n)) names in
      f dir stores)

let project_status_cases =
  let case name kinds expected =
    Alcotest.test_case name `Quick (fun () ->
        let events =
          discarded ~seq:1 ()
          :: List.mapi (fun i k -> later ~seq:(i + 2) k) kinds
        in
        Alcotest.check status_t name expected (single_status events))
  in
  [
    case "discarded is restorable" [] Restorable;
    case "restored after discarded is restored" [ Restored ] Restored;
    case "restore_failed after discarded stays restorable" [ Restore_failed ]
      Restorable;
    case "purged after discarded is purged" [ Purged ] Purged;
    case "observed_expired after discarded is expired" [ Observed_expired ]
      Expired;
    case "restore_failed then restored is restored"
      [ Restore_failed; Restored ]
      Restored;
    case "restored then purged is purged" [ Restored; Purged ] Purged;
    case "gc_ran does not change status" [ Gc_ran ] Restorable;
    case "discard_failed does not change status" [ Discard_failed ] Restorable;
  ]

let test_project_fills_item_fields () =
  let store = store_at "/s" in
  let events =
    [
      discarded ~seq:5 ~ts:1234.5 ~op:7 ~item:9 ~src:"/work/dist"
        ~dest:"/s/graveyard/9/dist" ~argv:"ddf dist" ();
    ]
  in
  match Ledger.project store events with
  | [ item ] ->
      Alcotest.check ids_t "item_id" (id 9) item.item_id;
      Alcotest.check ids_t "op_id" (id 7) item.op_id;
      Alcotest.(check string) "src" "/work/dist" item.src;
      Alcotest.(check string) "dest" "/s/graveyard/9/dist" item.dest;
      Alcotest.(check (float 0.)) "discarded_at" 1234.5 item.discarded_at;
      Alcotest.(check string) "argv" "ddf dist" item.argv;
      Alcotest.(check string) "store root" "/s" item.store.root
  | _ -> Alcotest.fail "expected one item"

let test_project_status_comes_from_seq_not_list_order () =
  let events =
    [ later ~seq:3 Restored; discarded ~seq:1 (); later ~seq:2 Restore_failed ]
  in
  Alcotest.check status_t "status" Restored (single_status events)

let test_project_discard_failed_never_yields_an_item () =
  let events =
    [
      {
        Events.seq = 1;
        event = draft ~kind:Discard_failed ~item:1 ~src:"/work/a" ();
      };
      { seq = 2; event = draft ~kind:Discard_failed ~op:2 ~src:"/work/b" () };
    ]
  in
  Alcotest.(check int) "items" 0 (List.length (project events))

let test_project_gc_ran_never_yields_an_item () =
  let events = [ { Events.seq = 1; event = draft ~kind:Gc_ran () } ] in
  Alcotest.(check int) "items" 0 (List.length (project events))

let test_project_ignores_events_for_items_never_discarded () =
  let events = [ later ~seq:1 Restored; later ~seq:2 Purged ] in
  Alcotest.(check int) "items" 0 (List.length (project events))

let test_project_tracks_each_item_separately () =
  let events =
    [
      discarded ~seq:1 ~ts:10. ~item:1 ();
      discarded ~seq:2 ~ts:20. ~item:2 ~src:"/work/b" ~dest:"/g/b" ();
      later ~seq:3 ~item:1 Restored;
    ]
  in
  Alcotest.(check (list (pair ids_t status_t)))
    "statuses"
    [ (id 2, Restorable); (id 1, Restored) ]
    (statuses (project events))

let test_project_orders_newest_first () =
  let events =
    [
      discarded ~seq:1 ~ts:10. ~item:1 ();
      discarded ~seq:2 ~ts:30. ~item:2 ();
      discarded ~seq:3 ~ts:20. ~item:3 ();
    ]
  in
  Alcotest.(check (list ids_t))
    "order"
    [ id 2; id 3; id 1 ]
    (item_ids (project events))

let test_project_breaks_ts_ties_by_seq () =
  let events =
    [
      discarded ~seq:1 ~ts:10. ~item:1 ();
      discarded ~seq:3 ~ts:10. ~item:3 ();
      discarded ~seq:2 ~ts:10. ~item:2 ();
    ]
  in
  Alcotest.(check (list ids_t))
    "higher seq first"
    [ id 3; id 2; id 1 ]
    (item_ids (project events))

let test_project_of_no_events_is_empty () =
  Alcotest.(check int) "items" 0 (List.length (project []))

let test_project_status_does_not_move_discarded_at () =
  let events = [ discarded ~seq:1 ~ts:10. (); later ~seq:2 ~ts:99. Restored ] in
  match project events with
  | [ item ] -> Alcotest.(check (float 0.)) "discarded_at" 10. item.discarded_at
  | _ -> Alcotest.fail "expected one item"

let expiry_setup dir (store : Store.t) =
  let present = Filename.concat dir "graveyard-present" in
  Test_support.write_file present "x";
  let missing = Filename.concat dir "graveyard-missing" in
  write_events store
    [
      draft ~ts:100. ~op:1 ~item:11 ~kind:Discarded ~src:"/work/p" ~dest:present
        ();
      draft ~ts:200. ~op:2 ~item:12 ~kind:Discarded ~src:"/work/m" ~dest:missing
        ~argv:"ddf m" ();
    ]

let test_load_appends_observed_expired_once () =
  with_stores [ "s" ] (fun dir stores ->
      let store = List.hd stores in
      expiry_setup dir store;
      let ctx, io =
        make_ctx
          ~env:[ ("DDF_ACTOR", "agent") ]
          ~argv:[ "ddf"; "list" ] ~now:5000. dir
      in
      let first = Ledger.load ctx stores in
      Alcotest.(check (list (pair ids_t status_t)))
        "first load"
        [ (id 12, Expired); (id 11, Restorable) ]
        (statuses first);
      let after_first = read_events store in
      Alcotest.(check int)
        "one Observed_expired" 1
        (count_kind Observed_expired after_first);
      let second = Ledger.load ctx stores in
      Alcotest.(check (list (pair ids_t status_t)))
        "second load"
        [ (id 12, Expired); (id 11, Restorable) ]
        (statuses second);
      Alcotest.(check int)
        "log unchanged by the second load" (List.length after_first)
        (List.length (read_events store));
      Alcotest.(check (list string)) "no notes" [] (Test_support.lines io.err))

let test_load_expiry_event_carries_the_context () =
  with_stores [ "s" ] (fun dir stores ->
      let store = List.hd stores in
      expiry_setup dir store;
      let ctx, _ =
        make_ctx
          ~env:[ ("DDF_ACTOR", "agent") ]
          ~argv:[ "ddf"; "list"; "-a" ] ~now:5000. dir
      in
      ignore (Ledger.load ctx stores);
      let expired =
        read_events store
        |> List.filter (fun (e : Events.t) -> e.event.kind = Observed_expired)
      in
      match expired with
      | [ { event; _ } ] ->
          Alcotest.check ids_t "op_id is the item's op" (id 2) event.op_id;
          Alcotest.(check (option ids_t)) "item_id" (Some (id 12)) event.item_id;
          Alcotest.(check (float 0.)) "ts is ctx.now" 5000. event.ts;
          Alcotest.(check string) "actor" "agent" event.actor;
          Alcotest.(check string) "cwd" dir event.cwd;
          Alcotest.(check string) "argv" "ddf list -a" event.argv
      | _ -> Alcotest.fail "expected exactly one Observed_expired")

let test_load_expiry_sticks_across_a_later_load_with_the_file_back () =
  with_stores [ "s" ] (fun dir stores ->
      let store = List.hd stores in
      expiry_setup dir store;
      let ctx, _ = make_ctx ~now:5000. dir in
      ignore (Ledger.load ctx stores);
      Test_support.write_file (Filename.concat dir "graveyard-missing") "back";
      Alcotest.(check (list (pair ids_t status_t)))
        "stays expired"
        [ (id 12, Expired); (id 11, Restorable) ]
        (statuses (Ledger.load ctx stores)))

let test_load_leaves_non_restorable_items_alone () =
  with_stores [ "s" ] (fun dir stores ->
      let store = List.hd stores in
      write_events store
        [
          draft ~op:1 ~item:1 ~src:"/work/a" ~dest:"/gone/a" ();
          draft ~op:2 ~item:1 ~kind:Restored ();
          draft ~op:3 ~item:2 ~src:"/work/b" ~dest:"/gone/b" ();
          draft ~op:3 ~item:2 ~kind:Purged ();
        ];
      let ctx, _ = make_ctx ~now:5000. dir in
      let items = Ledger.load ctx stores in
      Alcotest.(check (list (pair ids_t status_t)))
        "statuses"
        [ (id 2, Purged); (id 1, Restored) ]
        (List.sort compare (statuses items) |> List.rev);
      Alcotest.(check int)
        "no Observed_expired" 0
        (count_kind Observed_expired (read_events store)))

let test_load_treats_a_dangling_symlink_as_present () =
  with_stores [ "s" ] (fun dir stores ->
      let store = List.hd stores in
      let link = Filename.concat dir "graveyard-link" in
      Unix.symlink "/nonexistent/target" link;
      write_events store [ draft ~item:1 ~src:"/work/l" ~dest:link () ];
      let ctx, _ = make_ctx ~now:5000. dir in
      Alcotest.(check (list (pair ids_t status_t)))
        "restorable"
        [ (id 1, Restorable) ]
        (statuses (Ledger.load ctx stores));
      Alcotest.(check int)
        "no Observed_expired" 0
        (count_kind Observed_expired (read_events store)))

let test_load_expires_when_a_dest_parent_is_a_file () =
  with_stores [ "s" ] (fun dir stores ->
      let store = List.hd stores in
      let blocker = Filename.concat dir "blocker" in
      Test_support.write_file blocker "x";
      write_events store
        [ draft ~item:1 ~src:"/work/a" ~dest:(Filename.concat blocker "a") () ];
      let ctx, _ = make_ctx ~now:5000. dir in
      Alcotest.(check (list (pair ids_t status_t)))
        "expired"
        [ (id 1, Expired) ]
        (statuses (Ledger.load ctx stores)))

let test_load_keeps_an_item_restorable_when_its_dest_cannot_be_checked () =
  with_stores [ "s" ] (fun dir stores ->
      let store = List.hd stores in
      let locked = Filename.concat dir "locked" in
      Test_support.mkdir_p locked;
      Test_support.write_file (Filename.concat locked "a") "x";
      write_events store
        [ draft ~item:1 ~src:"/work/a" ~dest:(Filename.concat locked "a") () ];
      Unix.chmod locked 0o000;
      Fun.protect
        ~finally:(fun () -> Unix.chmod locked 0o755)
        (fun () ->
          let ctx, _ = make_ctx ~now:5000. dir in
          Alcotest.(check (list (pair ids_t status_t)))
            "restorable"
            [ (id 1, Restorable) ]
            (statuses (Ledger.load ctx stores));
          Alcotest.(check int)
            "no Observed_expired" 0
            (count_kind Observed_expired (read_events store))))

let test_load_skips_a_missing_db_silently_and_does_not_create_it () =
  with_stores [ "absent" ] (fun dir stores ->
      let store = List.hd stores in
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int) "items" 0 (List.length (Ledger.load ctx stores));
      Alcotest.(check (list string)) "no notes" [] (Test_support.lines io.err);
      Alcotest.(check bool)
        "db not created" false
        (Test_support.exists store.db);
      Alcotest.(check bool)
        "root not created" false
        (Test_support.exists store.root))

let test_load_does_not_create_a_db_in_an_existing_empty_store () =
  with_stores [ "empty" ] (fun dir stores ->
      let store = List.hd stores in
      Test_support.mkdir_p store.root;
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int) "items" 0 (List.length (Ledger.load ctx stores));
      Alcotest.(check (list string)) "no notes" [] (Test_support.lines io.err);
      Alcotest.(check bool)
        "db not created" false
        (Test_support.exists store.db))

let test_load_notes_an_unreadable_store_once_and_loads_the_rest () =
  with_stores [ "broken"; "good" ] (fun dir stores ->
      let broken = List.nth stores 0 and good = List.nth stores 1 in
      Test_support.mkdir_p broken.db;
      write_events good [ draft ~item:1 ~src:"/work/a" ~dest:"/gone" () ];
      let ctx, io = make_ctx ~now:5000. dir in
      let items = Ledger.load ctx stores in
      Alcotest.(check (list ids_t))
        "good store still loads"
        [ id 1 ]
        (item_ids items);
      match Test_support.lines io.err with
      | [ note ] ->
          Alcotest.(check bool)
            ("note names the store: " ^ note)
            true
            (let re = broken.root in
             let n = String.length re in
             let rec at i =
               i + n <= String.length note
               && (String.sub note i n = re || at (i + 1))
             in
             at 0)
      | notes -> Alcotest.failf "expected one note, got %d" (List.length notes))

let test_load_notes_a_corrupt_db_once_and_leaves_it_untouched () =
  with_stores [ "corrupt" ] (fun dir stores ->
      let store = List.hd stores in
      Test_support.write_file store.db "not a database\n";
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int) "items" 0 (List.length (Ledger.load ctx stores));
      Alcotest.(check int)
        "one note" 1
        (List.length (Test_support.lines io.err));
      Alcotest.(check string)
        "file untouched" "not a database\n"
        (Test_support.read_file store.db))

let test_load_merges_stores_newest_first_and_keeps_each_store () =
  with_stores [ "local"; "global" ] (fun dir stores ->
      let local = List.nth stores 0 and global = List.nth stores 1 in
      write_events local
        [
          draft ~ts:100. ~op:1 ~item:1 ~src:"/work/a" ~dest:"/gone/a" ();
          draft ~ts:300. ~op:3 ~item:3 ~src:"/work/c" ~dest:"/gone/c" ();
        ];
      write_events global
        [ draft ~ts:200. ~op:2 ~item:2 ~src:"/work/b" ~dest:"/gone/b" () ];
      let ctx, _ = make_ctx ~now:5000. dir in
      let items = Ledger.load ctx stores in
      Alcotest.(check (list ids_t))
        "order"
        [ id 3; id 2; id 1 ]
        (item_ids items);
      Alcotest.(check (list string))
        "each item keeps its own store"
        [ local.root; global.root; local.root ]
        (List.map (fun (i : Ledger.item) -> i.store.root) items))

let test_load_writes_expiry_to_the_items_own_store_only () =
  with_stores [ "local"; "global" ] (fun dir stores ->
      let local = List.nth stores 0 and global = List.nth stores 1 in
      let present = Filename.concat dir "present" in
      Test_support.write_file present "x";
      write_events local [ draft ~item:1 ~src:"/work/a" ~dest:present () ];
      write_events global
        [ draft ~op:2 ~item:2 ~src:"/work/b" ~dest:"/gone/b" () ];
      let ctx, _ = make_ctx ~now:5000. dir in
      ignore (Ledger.load ctx stores);
      Alcotest.(check int)
        "local log" 0
        (count_kind Observed_expired (read_events local));
      Alcotest.(check int)
        "global log" 1
        (count_kind Observed_expired (read_events global)))

let test_load_of_no_stores_is_empty () =
  with_stores [] (fun dir _ ->
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int) "items" 0 (List.length (Ledger.load ctx []));
      Alcotest.(check (list string)) "no notes" [] (Test_support.lines io.err))

let item_of ?(store = nowhere) events =
  match Ledger.project store events with
  | [ i ] -> i
  | _ -> Alcotest.fail "expected one item"

let items_of events = project events

let test_ops_groups_items_by_op () =
  let items =
    items_of
      [
        discarded ~seq:1 ~ts:10. ~op:1 ~item:1 ~argv:"ddf a b" ();
        discarded ~seq:2 ~ts:10. ~op:1 ~item:2 ~src:"/work/b" ~dest:"/g/b"
          ~argv:"ddf a b" ();
        discarded ~seq:3 ~ts:20. ~op:2 ~item:3 ~src:"/work/c" ~dest:"/g/c"
          ~argv:"ddf c" ();
      ]
  in
  match Ledger.ops items with
  | [ newer; older ] ->
      Alcotest.check ids_t "newest op first" (id 2) newer.op_id;
      Alcotest.(check string) "argv" "ddf c" newer.argv;
      Alcotest.(check (list ids_t))
        "newer items"
        [ id 3 ]
        (item_ids newer.items);
      Alcotest.check ids_t "older op" (id 1) older.op_id;
      Alcotest.(check string) "older argv" "ddf a b" older.argv;
      Alcotest.(check (float 0.)) "discarded_at" 10. older.discarded_at;
      Alcotest.(check (list ids_t))
        "items in discard order"
        [ id 1; id 2 ]
        (item_ids older.items)
  | ops -> Alcotest.failf "expected 2 ops, got %d" (List.length ops)

let test_ops_orders_interleaved_ops_by_when_they_began () =
  let items =
    items_of
      [
        discarded ~seq:1 ~ts:10. ~op:1 ~item:1 ();
        discarded ~seq:2 ~ts:20. ~op:2 ~item:2 ();
        discarded ~seq:3 ~ts:30. ~op:1 ~item:3 ();
      ]
  in
  Alcotest.(check (list ids_t))
    "op order"
    [ id 2; id 1 ]
    (List.map (fun (o : Ledger.op) -> o.op_id) (Ledger.ops items));
  match Ledger.ops items with
  | [ _; op1 ] ->
      Alcotest.(check (list ids_t))
        "op 1 holds both items"
        [ id 1; id 3 ]
        (item_ids op1.items)
  | _ -> Alcotest.fail "expected 2 ops"

let test_ops_keeps_items_of_every_status () =
  let items =
    items_of
      [
        discarded ~seq:1 ~item:1 ();
        discarded ~seq:2 ~item:2 ~src:"/work/b" ~dest:"/g/b" ();
        later ~seq:3 ~item:2 Restored;
      ]
  in
  match Ledger.ops items with
  | [ op ] ->
      Alcotest.(check (list (pair ids_t status_t)))
        "statuses"
        [ (id 1, Restorable); (id 2, Restored) ]
        (statuses op.items)
  | _ -> Alcotest.fail "expected one op"

let test_ops_keeps_each_ops_store () =
  let s1 = store_at "/s1" and s2 = store_at "/s2" in
  let items =
    Ledger.project s1 [ discarded ~seq:1 ~ts:10. ~op:1 ~item:1 () ]
    @ Ledger.project s2 [ discarded ~seq:1 ~ts:20. ~op:2 ~item:2 () ]
  in
  Alcotest.(check (list string))
    "stores" [ "/s2"; "/s1" ]
    (List.map (fun (o : Ledger.op) -> o.store.root) (Ledger.ops items))

let test_ops_of_no_items_is_empty () =
  Alcotest.(check int) "ops" 0 (List.length (Ledger.ops []))

let test_in_scope_uses_the_item_src () =
  let item = item_of [ discarded ~seq:1 ~src:"/work/proj/dist" () ] in
  let check name cwd expected =
    Alcotest.(check bool) name expected (Ledger.in_scope ~cwd item)
  in
  check "parent dir" "/work/proj" true;
  check "src itself" "/work/proj/dist" true;
  check "grandparent" "/work" true;
  check "root" "/" true;
  check "sibling dir sharing a name prefix" "/work/pro" false;
  check "child of the item" "/work/proj/dist/sub" false;
  check "elsewhere" "/other" false

let test_resolve_target_finds_an_item_by_id_prefix () =
  let items =
    items_of
      [
        discarded ~seq:1 ~op:1 ~item:1 ();
        discarded ~seq:2 ~ts:2000. ~op:2 ~item:0x9c1e ~src:"/work/b"
          ~dest:"/g/b" ();
      ]
  in
  match Ledger.resolve_target ~cwd:"/work" items "9c1e" with
  | Ids.Unique (Item i) -> Alcotest.check ids_t "item" (id 0x9c1e) i.item_id
  | _ -> Alcotest.fail "expected Unique Item"

let test_resolve_target_finds_an_op_by_id_prefix () =
  let items =
    items_of
      [
        discarded ~seq:1 ~ts:10. ~op:0x7f3a ~item:1 ();
        discarded ~seq:2 ~ts:10. ~op:0x7f3a ~item:2 ~src:"/work/b" ~dest:"/g/b"
          ();
        discarded ~seq:3 ~ts:20. ~op:3 ~item:3 ~src:"/work/c" ~dest:"/g/c" ();
      ]
  in
  match Ledger.resolve_target ~cwd:"/work" items "7f3a" with
  | Ids.Unique (Op o) ->
      Alcotest.check ids_t "op" (id 0x7f3a) o.op_id;
      Alcotest.(check (list ids_t)) "items" [ id 1; id 2 ] (item_ids o.items)
  | _ -> Alcotest.fail "expected Unique Op"

let test_resolve_target_accepts_a_full_id () =
  let full = "0123456789abcdef" in
  let items =
    [
      item_of
        [
          {
            Events.seq = 1;
            event =
              {
                (draft ~item:1 ~src:"/work/a" ~dest:"/g/a" ()) with
                item_id = Some (hex full);
              };
          };
        ];
    ]
  in
  match Ledger.resolve_target ~cwd:"/work" items full with
  | Ids.Unique (Item i) -> Alcotest.check ids_t "item" (hex full) i.item_id
  | _ -> Alcotest.fail "expected Unique Item"

let test_resolve_target_reports_ambiguous_prefixes () =
  let items =
    items_of
      [
        discarded ~seq:1 ~ts:10. ~op:1 ~item:0xab121 ();
        discarded ~seq:2 ~ts:20. ~op:2 ~item:0xab122 ~src:"/work/b" ~dest:"/g/b"
          ();
      ]
  in
  match Ledger.resolve_target ~cwd:"/work" items "ab12" with
  | Ids.Ambiguous found ->
      let ids =
        List.map
          (function Ledger.Item i -> i.item_id | Ledger.Op o -> o.op_id)
          found
      in
      Alcotest.(check (list ids_t))
        "candidates"
        [ id 0xab121; id 0xab122 ]
        (List.sort compare ids)
  | _ -> Alcotest.fail "expected Ambiguous"

let test_resolve_target_reports_a_prefix_shared_by_an_op_and_an_item () =
  let items = items_of [ discarded ~seq:1 ~op:0xcafe1 ~item:0xcafe2 () ] in
  match Ledger.resolve_target ~cwd:"/work" items "cafe" with
  | Ids.Ambiguous [ a; b ] ->
      let is_op = function Ledger.Op _ -> true | Ledger.Item _ -> false in
      Alcotest.(check (list bool))
        "one op and one item" [ true; false ]
        (List.sort (fun x y -> compare y x) [ is_op a; is_op b ])
  | _ -> Alcotest.fail "expected Ambiguous"

let test_resolve_target_finds_items_of_any_status_by_id () =
  let items =
    items_of
      [ discarded ~seq:1 ~item:0xdead1 (); later ~seq:2 ~item:0xdead1 Purged ]
  in
  match Ledger.resolve_target ~cwd:"/work" items "dead" with
  | Ids.Unique (Item i) -> Alcotest.check status_t "status" Purged i.status
  | _ -> Alcotest.fail "expected Unique Item"

let path_fixture f =
  Test_support.with_tmp_dir (fun dir ->
      Test_support.mkdir_p (Filename.concat dir "proj");
      f dir)

let src_in dir name = Filename.concat (Filename.concat dir "proj") name

let test_resolve_target_prefers_an_id_over_a_path () =
  path_fixture (fun dir ->
      let items =
        items_of
          [
            discarded ~seq:1 ~ts:10. ~op:1 ~item:0xabcd1
              ~src:(src_in dir "other") ~dest:"/g/1" ();
            discarded ~seq:2 ~ts:20. ~op:2 ~item:2 ~src:(src_in dir "abcd")
              ~dest:"/g/2" ();
          ]
      in
      match
        Ledger.resolve_target ~cwd:(Filename.concat dir "proj") items "abcd"
      with
      | Ids.Unique (Item i) ->
          Alcotest.check ids_t "id match wins" (id 0xabcd1) i.item_id
      | _ -> Alcotest.fail "expected Unique Item")

let test_resolve_target_resolves_a_relative_path () =
  path_fixture (fun dir ->
      let items =
        items_of [ discarded ~seq:1 ~item:5 ~src:(src_in dir "dist") () ]
      in
      let cwd = Filename.concat dir "proj" in
      List.iter
        (fun arg ->
          match Ledger.resolve_target ~cwd items arg with
          | Ids.Unique (Item i) -> Alcotest.check ids_t arg (id 5) i.item_id
          | _ -> Alcotest.failf "%s: expected Unique Item" arg)
        [ "dist"; "./dist"; "dist/"; "../proj/dist"; src_in dir "dist" ])

let test_resolve_target_picks_the_newest_restorable_copy_of_a_path () =
  path_fixture (fun dir ->
      let src = src_in dir "dist" in
      let items =
        items_of
          [
            discarded ~seq:1 ~ts:10. ~op:1 ~item:1 ~src ~dest:"/g/1" ();
            discarded ~seq:2 ~ts:20. ~op:2 ~item:2 ~src ~dest:"/g/2" ();
            discarded ~seq:3 ~ts:30. ~op:3 ~item:3 ~src ~dest:"/g/3" ();
            later ~seq:4 ~op:3 ~item:3 Restored;
          ]
      in
      match
        Ledger.resolve_target ~cwd:(Filename.concat dir "proj") items "dist"
      with
      | Ids.Unique (Item i) ->
          Alcotest.check ids_t "newest restorable" (id 2) i.item_id
      | _ -> Alcotest.fail "expected Unique Item")

let test_resolve_target_follows_symlinked_parents () =
  path_fixture (fun dir ->
      Unix.symlink "proj" (Filename.concat dir "link");
      let items =
        items_of [ discarded ~seq:1 ~item:5 ~src:(src_in dir "dist") () ]
      in
      match Ledger.resolve_target ~cwd:dir items "link/dist" with
      | Ids.Unique (Item i) -> Alcotest.check ids_t "item" (id 5) i.item_id
      | _ -> Alcotest.fail "expected Unique Item")

let test_resolve_target_is_missing_without_a_restorable_copy () =
  path_fixture (fun dir ->
      let src = src_in dir "dist" in
      let items =
        items_of
          [ discarded ~seq:1 ~item:1 ~src (); later ~seq:2 ~item:1 Restored ]
      in
      let cwd = Filename.concat dir "proj" in
      let missing arg =
        match Ledger.resolve_target ~cwd items arg with
        | Ids.Missing -> ()
        | _ -> Alcotest.failf "%s: expected Missing" arg
      in
      missing "dist";
      missing "never-discarded";
      missing "no-such-dir/dist";
      missing "ab";
      missing "")

let restorable_ops_fixture () =
  items_of
    [
      discarded ~seq:1 ~ts:10. ~op:1 ~item:1 ~src:"/work/a/x" ~dest:"/g/1" ();
      discarded ~seq:2 ~ts:20. ~op:2 ~item:2 ~src:"/work/b/y" ~dest:"/g/2" ();
      discarded ~seq:3 ~ts:30. ~op:3 ~item:3 ~src:"/work/a/z" ~dest:"/g/3" ();
    ]

let op_id_of = function Some (o : Ledger.op) -> Some o.op_id | None -> None

let test_next_undo_picks_the_newest_op () =
  Alcotest.(check (option ids_t))
    "op"
    (Some (id 3))
    (op_id_of
       (Ledger.next_undo ~cwd:"/" ~anywhere:false (restorable_ops_fixture ())))

let test_next_undo_respects_scope () =
  let items = restorable_ops_fixture () in
  Alcotest.(check (option ids_t))
    "cwd /work/b"
    (Some (id 2))
    (op_id_of (Ledger.next_undo ~cwd:"/work/b" ~anywhere:false items));
  Alcotest.(check (option ids_t))
    "cwd /work/a"
    (Some (id 3))
    (op_id_of (Ledger.next_undo ~cwd:"/work/a" ~anywhere:false items));
  Alcotest.(check (option ids_t))
    "cwd /elsewhere" None
    (op_id_of (Ledger.next_undo ~cwd:"/elsewhere" ~anywhere:false items))

let test_next_undo_anywhere_drops_the_scope () =
  let items = restorable_ops_fixture () in
  Alcotest.(check (option ids_t))
    "op"
    (Some (id 3))
    (op_id_of (Ledger.next_undo ~cwd:"/work/b" ~anywhere:true items));
  Alcotest.(check (option ids_t))
    "op from a cwd with nothing under it"
    (Some (id 3))
    (op_id_of (Ledger.next_undo ~cwd:"/elsewhere" ~anywhere:true items))

let test_next_undo_skips_ops_with_nothing_restorable () =
  let items =
    items_of
      [
        discarded ~seq:1 ~ts:10. ~op:1 ~item:1 ~dest:"/g/1" ();
        discarded ~seq:2 ~ts:20. ~op:2 ~item:2 ~dest:"/g/2" ();
        discarded ~seq:3 ~ts:30. ~op:3 ~item:3 ~dest:"/g/3" ();
        discarded ~seq:4 ~ts:40. ~op:4 ~item:4 ~dest:"/g/4" ();
        later ~seq:5 ~op:2 ~item:2 Restored;
        later ~seq:6 ~op:3 ~item:3 Purged;
        later ~seq:7 ~op:4 ~item:4 Observed_expired;
      ]
  in
  Alcotest.(check (option ids_t))
    "op"
    (Some (id 1))
    (op_id_of (Ledger.next_undo ~cwd:"/work" ~anywhere:false items))

let test_next_undo_returns_only_restorable_items () =
  let items =
    items_of
      [
        discarded ~seq:1 ~ts:10. ~op:1 ~item:1 ~src:"/work/a" ~dest:"/g/1" ();
        discarded ~seq:2 ~ts:10. ~op:1 ~item:2 ~src:"/work/b" ~dest:"/g/2" ();
        discarded ~seq:3 ~ts:10. ~op:1 ~item:3 ~src:"/work/c" ~dest:"/g/3" ();
        later ~seq:4 ~op:1 ~item:1 Restored;
        later ~seq:5 ~op:1 ~item:3 Observed_expired;
      ]
  in
  match Ledger.next_undo ~cwd:"/work" ~anywhere:false items with
  | Some op ->
      Alcotest.(check (list (pair ids_t status_t)))
        "items"
        [ (id 2, Restorable) ]
        (statuses op.items)
  | None -> Alcotest.fail "expected an op"

let test_next_undo_includes_out_of_scope_items_of_the_chosen_op () =
  let items =
    items_of
      [
        discarded ~seq:1 ~ts:10. ~op:1 ~item:1 ~src:"/work/a/x" ~dest:"/g/1" ();
        discarded ~seq:2 ~ts:10. ~op:1 ~item:2 ~src:"/work/b/y" ~dest:"/g/2" ();
      ]
  in
  match Ledger.next_undo ~cwd:"/work/a" ~anywhere:false items with
  | Some op ->
      Alcotest.(check (list ids_t))
        "whole op"
        [ id 1; id 2 ]
        (item_ids op.items)
  | None -> Alcotest.fail "expected an op"

let test_next_undo_walks_the_stack_as_ops_get_restored () =
  let discards =
    [
      discarded ~seq:1 ~ts:10. ~op:1 ~item:1 ~dest:"/g/1" ();
      discarded ~seq:2 ~ts:20. ~op:2 ~item:2 ~dest:"/g/2" ();
      discarded ~seq:3 ~ts:30. ~op:3 ~item:3 ~dest:"/g/3" ();
    ]
  in
  let step events expected_op =
    Alcotest.(check (option ids_t))
      "next op" expected_op
      (op_id_of
         (Ledger.next_undo ~cwd:"/work" ~anywhere:false (project events)))
  in
  step discards (Some (id 3));
  let after_first = discards @ [ later ~seq:4 ~op:9 ~item:3 Restored ] in
  step after_first (Some (id 2));
  let after_second = after_first @ [ later ~seq:5 ~op:9 ~item:2 Restored ] in
  step after_second (Some (id 1));
  step (after_second @ [ later ~seq:6 ~op:9 ~item:1 Restored ]) None

let test_next_undo_of_no_items_is_none () =
  Alcotest.(check (option ids_t))
    "op" None
    (op_id_of (Ledger.next_undo ~cwd:"/work" ~anywhere:true []))

let () =
  Alcotest.run "Ledger"
    [
      ("project status", project_status_cases);
      ( "project",
        [
          Alcotest.test_case "fills every item field from the discard" `Quick
            test_project_fills_item_fields;
          Alcotest.test_case "status follows seq, not list order" `Quick
            test_project_status_comes_from_seq_not_list_order;
          Alcotest.test_case "discard_failed never yields an item" `Quick
            test_project_discard_failed_never_yields_an_item;
          Alcotest.test_case "gc_ran never yields an item" `Quick
            test_project_gc_ran_never_yields_an_item;
          Alcotest.test_case "events for an item never discarded yield nothing"
            `Quick test_project_ignores_events_for_items_never_discarded;
          Alcotest.test_case "each item keeps its own status" `Quick
            test_project_tracks_each_item_separately;
          Alcotest.test_case "orders newest first" `Quick
            test_project_orders_newest_first;
          Alcotest.test_case "breaks ts ties with the higher seq first" `Quick
            test_project_breaks_ts_ties_by_seq;
          Alcotest.test_case "no events project to no items" `Quick
            test_project_of_no_events_is_empty;
          Alcotest.test_case "later events do not move discarded_at" `Quick
            test_project_status_does_not_move_discarded_at;
        ] );
      ( "load",
        [
          Alcotest.test_case
            "appends Observed_expired once, not on a second load" `Quick
            test_load_appends_observed_expired_once;
          Alcotest.test_case
            "the expiry event carries ctx actor, cwd, argv, now" `Quick
            test_load_expiry_event_carries_the_context;
          Alcotest.test_case "an expired item stays expired if the file returns"
            `Quick
            test_load_expiry_sticks_across_a_later_load_with_the_file_back;
          Alcotest.test_case "restored and purged items are left alone" `Quick
            test_load_leaves_non_restorable_items_alone;
          Alcotest.test_case "a dangling symlink at dest counts as present"
            `Quick test_load_treats_a_dangling_symlink_as_present;
          Alcotest.test_case "a dest under a regular file counts as missing"
            `Quick test_load_expires_when_a_dest_parent_is_a_file;
          Alcotest.test_case "a dest that cannot be checked stays restorable"
            `Quick
            test_load_keeps_an_item_restorable_when_its_dest_cannot_be_checked;
          Alcotest.test_case "a missing db is skipped silently and not created"
            `Quick test_load_skips_a_missing_db_silently_and_does_not_create_it;
          Alcotest.test_case "an existing store without a db gets none" `Quick
            test_load_does_not_create_a_db_in_an_existing_empty_store;
          Alcotest.test_case "an unreadable store gets one note, the rest load"
            `Quick test_load_notes_an_unreadable_store_once_and_loads_the_rest;
          Alcotest.test_case "a corrupt db gets one note and stays untouched"
            `Quick test_load_notes_a_corrupt_db_once_and_leaves_it_untouched;
          Alcotest.test_case "merges stores newest first, each with its store"
            `Quick test_load_merges_stores_newest_first_and_keeps_each_store;
          Alcotest.test_case "expiry is written to the item's own store" `Quick
            test_load_writes_expiry_to_the_items_own_store_only;
          Alcotest.test_case "no stores load to no items" `Quick
            test_load_of_no_stores_is_empty;
        ] );
      ( "ops",
        [
          Alcotest.test_case "groups items by op, newest op first" `Quick
            test_ops_groups_items_by_op;
          Alcotest.test_case "interleaved ops order by when they began" `Quick
            test_ops_orders_interleaved_ops_by_when_they_began;
          Alcotest.test_case "keeps items of every status" `Quick
            test_ops_keeps_items_of_every_status;
          Alcotest.test_case "keeps each op's store" `Quick
            test_ops_keeps_each_ops_store;
          Alcotest.test_case "no items group to no ops" `Quick
            test_ops_of_no_items_is_empty;
        ] );
      ( "in_scope",
        [
          Alcotest.test_case "tests the item src against cwd" `Quick
            test_in_scope_uses_the_item_src;
        ] );
      ( "resolve_target",
        [
          Alcotest.test_case "finds an item by ID prefix" `Quick
            test_resolve_target_finds_an_item_by_id_prefix;
          Alcotest.test_case "finds an op by ID prefix" `Quick
            test_resolve_target_finds_an_op_by_id_prefix;
          Alcotest.test_case "accepts a full 16 character ID" `Quick
            test_resolve_target_accepts_a_full_id;
          Alcotest.test_case "reports an ambiguous prefix" `Quick
            test_resolve_target_reports_ambiguous_prefixes;
          Alcotest.test_case "reports a prefix shared by an op and an item"
            `Quick
            test_resolve_target_reports_a_prefix_shared_by_an_op_and_an_item;
          Alcotest.test_case "finds items of any status by ID" `Quick
            test_resolve_target_finds_items_of_any_status_by_id;
          Alcotest.test_case "prefers an ID over a path" `Quick
            test_resolve_target_prefers_an_id_over_a_path;
          Alcotest.test_case "resolves relative paths and trailing slashes"
            `Quick test_resolve_target_resolves_a_relative_path;
          Alcotest.test_case "a path picks the newest restorable copy" `Quick
            test_resolve_target_picks_the_newest_restorable_copy_of_a_path;
          Alcotest.test_case "a path through a symlinked parent matches" `Quick
            test_resolve_target_follows_symlinked_parents;
          Alcotest.test_case "no restorable copy or match is Missing" `Quick
            test_resolve_target_is_missing_without_a_restorable_copy;
        ] );
      ( "next_undo",
        [
          Alcotest.test_case "picks the newest op" `Quick
            test_next_undo_picks_the_newest_op;
          Alcotest.test_case "respects the cwd scope" `Quick
            test_next_undo_respects_scope;
          Alcotest.test_case "anywhere drops the scope" `Quick
            test_next_undo_anywhere_drops_the_scope;
          Alcotest.test_case "skips ops with nothing restorable" `Quick
            test_next_undo_skips_ops_with_nothing_restorable;
          Alcotest.test_case "returns only restorable items" `Quick
            test_next_undo_returns_only_restorable_items;
          Alcotest.test_case "keeps out-of-scope items of the chosen op" `Quick
            test_next_undo_includes_out_of_scope_items_of_the_chosen_op;
          Alcotest.test_case "walks the stack as ops are restored" `Quick
            test_next_undo_walks_the_stack_as_ops_get_restored;
          Alcotest.test_case "no items means nothing to undo" `Quick
            test_next_undo_of_no_items_is_none;
        ] );
    ]
