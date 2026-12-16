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
      let err = Test_support.lines io.err in
      Alcotest.(check (list string))
        "one report" [ "-- UNREADABLE STORE" ] (Test_support.headers err);
      Alcotest.(check bool)
        "names the store" true
        (Test_support.contains ~sub:broken.root (Test_support.prose err)))

let test_load_notes_a_corrupt_db_once_and_leaves_it_untouched () =
  with_stores [ "corrupt" ] (fun dir stores ->
      let store = List.hd stores in
      Test_support.write_file store.db "not a database\n";
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int) "items" 0 (List.length (Ledger.load ctx stores));
      Alcotest.(check int)
        "one report" 1
        (List.length Test_support.(headers (lines io.err)));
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

module G = QCheck2.Gen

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

let srcs = [ "/work/a/x"; "/work/a/z"; "/work/b/y"; "/elsewhere/q" ]
let cwds = [ "/"; "/work"; "/work/a"; "/work/b"; "/elsewhere"; "/nowhere" ]

let ids_gen =
  G.(
    let* pool = list_size (int_range 2 10) Test_support.id_gen in
    let pool = List.sort_uniq compare pool in
    let n_ops = max 1 (List.length pool / 3) in
    return
      ( List.filteri (fun i _ -> i < n_ops) pool,
        List.filteri (fun i _ -> i >= n_ops) pool ))

let item_drafts ~ops item : Events.draft list G.t =
  G.(
    let* op_id = oneof_list ops in
    let* src = oneof_list srcs in
    let* ts = oneof_list [ 10.; 20.; 30. ] in
    let* times_discarded = oneof_list_weighted [ (1, 0); (8, 1); (1, 2) ] in
    let* later = list_size (int_range 0 3) (oneof_list all_kinds) in
    let event kind : Events.draft =
      {
        ts;
        op_id;
        item_id = Some item;
        kind;
        src = Some src;
        dest = Some ("/g/" ^ Ids.to_string item);
        actor = "user";
        cwd = "/work";
        argv = "ddf " ^ Ids.to_string op_id;
        detail = None;
      }
    in
    return
      (List.init times_discarded (fun _ -> event Discarded)
      @ List.map event later))

let history_gen ~ops ~items : Events.t list G.t =
  G.(
    let* per_item = flatten_list (List.map (item_drafts ~ops) items) in
    let* op_id = oneof_list ops in
    let* stray_kinds = list_size (int_range 0 2) (oneof_list all_kinds) in
    let stray =
      List.map
        (fun kind -> { (draft ~kind ()) with op_id; item_id = None })
        stray_kinds
    in
    let drafts = List.concat per_item @ stray in
    let* seqs = shuffle_list (List.init (List.length drafts) succ) in
    shuffle_list
      (List.map2 (fun seq event -> { Events.seq; event }) seqs drafts))

let print_history events =
  events
  |> List.sort (fun (a : Events.t) b -> compare a.seq b.seq)
  |> List.map (fun (e : Events.t) ->
         Printf.sprintf "%d %s op=%s item=%s ts=%g src=%s" e.seq
           (Events.kind_to_string e.event.kind)
           (Ids.to_string e.event.op_id)
           (Option.fold ~none:"-" ~some:Ids.to_string e.event.item_id)
           e.event.ts
           (Option.value e.event.src ~default:"-"))
  |> String.concat "\n"

let one_store_gen =
  G.(
    let* ops, items = ids_gen in
    history_gen ~ops ~items)

let s1 = store_at "/s1"
let s2 = store_at "/s2"

let two_store_items_gen =
  G.(
    let* ops, items = ids_gen in
    let* h1 = history_gen ~ops ~items in
    let+ h2 = history_gen ~ops ~items in
    (h1, h2))

let merged (h1, h2) =
  Ledger.project s1 h1 @ Ledger.project s2 h2
  |> List.stable_sort (fun (a : Ledger.item) b ->
         Float.compare b.discarded_at a.discarded_at)

let print_two (h1, h2) =
  "store s1:\n" ^ print_history h1 ^ "\nstore s2:\n" ^ print_history h2

let spec_status : Events.kind -> Ledger.status option = function
  | Discarded | Restore_failed -> Some Restorable
  | Restored -> Some Restored
  | Purged -> Some Purged
  | Observed_expired -> Some Expired
  | Discard_failed | Gc_ran -> None

let project_model store (events : Events.t list) =
  let by_seq = List.sort (fun (a : Events.t) b -> compare a.seq b.seq) events in
  let of_item id =
    List.filter (fun (e : Events.t) -> e.event.item_id = Some id) by_seq
  in
  by_seq
  |> List.filter_map (fun (e : Events.t) ->
         match e.event with
         | {
          kind = Discarded;
          item_id = Some id;
          src = Some src;
          dest = Some dest;
          _;
         }
           when List.find
                  (fun (d : Events.t) -> d.event.kind = Discarded)
                  (of_item id)
                == e ->
             let latest =
               List.fold_left
                 (fun acc (x : Events.t) ->
                   Option.value (spec_status x.event.kind) ~default:acc)
                 Ledger.Restorable (of_item id)
             in
             Some
               ( e.seq,
                 {
                   Ledger.item_id = id;
                   op_id = e.event.op_id;
                   src;
                   dest;
                   discarded_at = e.event.ts;
                   argv = e.event.argv;
                   status = latest;
                   store;
                 } )
         | _ -> None)
  |> List.sort (fun (sa, (a : Ledger.item)) (sb, b) ->
         compare (b.discarded_at, sb) (a.discarded_at, sa))
  |> List.map snd

let project_matches_the_model =
  Test_support.qcheck "project matches the spec model for any history"
    one_store_gen ~print:print_history (fun events ->
      Ledger.project s1 events = project_model s1 events)

let key (i : Ledger.item) = (i.item_id, i.store.root)

let rec non_increasing = function
  | a :: (b :: _ as rest) -> a >= b && non_increasing rest
  | _ -> true

let ops_partition_items_by_op_and_store =
  Test_support.qcheck "ops partition items by op and store, newest op first"
    two_store_items_gen ~print:print_two (fun histories ->
      let items = merged histories in
      let ops = Ledger.ops items in
      let op_key (o : Ledger.op) = (o.op_id, o.store.root) in
      let same_op o (i : Ledger.item) = (i.op_id, i.store.root) = op_key o in
      List.sort compare
        (List.map key (List.concat_map (fun (o : Ledger.op) -> o.items) ops))
      = List.sort compare (List.map key items)
      && List.length (List.sort_uniq compare (List.map op_key ops))
         = List.length ops
      && non_increasing (List.map (fun (o : Ledger.op) -> o.discarded_at) ops)
      && List.for_all
           (fun (o : Ledger.op) ->
             o.items = List.rev (List.filter (same_op o) items)
             && o.argv = (List.hd o.items).argv
             && o.discarded_at
                = List.fold_left min infinity
                    (List.map (fun (i : Ledger.item) -> i.discarded_at) o.items))
           ops)

let target_view = function
  | Ledger.Op o -> (0, o.op_id)
  | Ledger.Item i -> (1, i.item_id)

let resolve_target_finds_every_id_prefix =
  let gen =
    G.(
      let* events = one_store_gen in
      let items = Ledger.project s1 events in
      let ids =
        List.map (fun (o : Ledger.op) -> o.op_id) (Ledger.ops items)
        @ item_ids items
      in
      let* id = if ids = [] then return (id 1) else oneof_list ids in
      let+ n = int_range 4 16 in
      (events, String.sub (Ids.to_string id) 0 n))
  in
  Test_support.qcheck "an ID prefix resolves to every op and item it starts" gen
    ~print:(fun (h, p) -> print_history h ^ "\nprefix " ^ p)
    (fun (events, prefix) ->
      let items = Ledger.project s1 events in
      let targets =
        List.map (fun o -> Ledger.Op o) (Ledger.ops items)
        @ List.map (fun i -> Ledger.Item i) items
      in
      let expected =
        List.filter
          (fun t ->
            String.starts_with ~prefix (Ids.to_string (snd (target_view t))))
          targets
      in
      match (Ledger.resolve_target ~cwd:"/work" items prefix, expected) with
      | Ids.Missing, [] -> true
      | Ids.Unique t, [ e ] -> t = e
      | Ids.Ambiguous found, _ :: _ :: _ ->
          List.sort compare (List.map target_view found)
          = List.sort compare (List.map target_view expected)
      | _ -> false)

let next_undo_model ~cwd ~anywhere items =
  Ledger.ops items
  |> List.find_map (fun (o : Ledger.op) ->
         let live =
           List.filter (fun (i : Ledger.item) -> i.status = Restorable) o.items
         in
         if List.exists (fun i -> anywhere || Ledger.in_scope ~cwd i) live then
           Some { o with items = live }
         else None)

let next_undo_matches_the_model =
  let gen = G.(triple two_store_items_gen (oneof_list cwds) bool) in
  Test_support.qcheck
    "next_undo is the newest op with a restorable item in scope" gen
    ~print:(fun (h, cwd, anywhere) ->
      Printf.sprintf "%s\ncwd=%s anywhere=%b" (print_two h) cwd anywhere)
    (fun (histories, cwd, anywhere) ->
      let items = merged histories in
      Ledger.next_undo ~cwd ~anywhere items
      = next_undo_model ~cwd ~anywhere items)

let undo_walks_the_stack_newest_first =
  Test_support.qcheck "repeated undo visits each live op once, newest first"
    two_store_items_gen ~print:print_two (fun histories ->
      let rec walk fuel items acc =
        match Ledger.next_undo ~cwd:"/" ~anywhere:true items with
        | None -> List.rev acc
        | Some _ when fuel = 0 -> List.rev acc
        | Some op ->
            let undone (i : Ledger.item) =
              List.exists (fun (j : Ledger.item) -> key j = key i) op.items
            in
            walk (fuel - 1)
              (List.map
                 (fun (i : Ledger.item) ->
                   if undone i then { i with status = Restored } else i)
                 items)
              ((op.op_id, op.store.root) :: acc)
      in
      let items = merged histories in
      let live =
        Ledger.ops items
        |> List.filter (fun (o : Ledger.op) ->
               List.exists
                 (fun (i : Ledger.item) -> i.status = Restorable)
                 o.items)
        |> List.map (fun (o : Ledger.op) -> (o.op_id, o.store.root))
      in
      walk (List.length items) items [] = live)

let () =
  Alcotest.run "Ledger"
    [
      ("project", [ project_matches_the_model ]);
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
      ("ops", [ ops_partition_items_by_op_and_store ]);
      ( "in_scope",
        [
          Alcotest.test_case "tests the item src against cwd" `Quick
            test_in_scope_uses_the_item_src;
        ] );
      ( "resolve_target",
        [
          resolve_target_finds_every_id_prefix;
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
        [ next_undo_matches_the_model; undo_walks_the_stack_newest_first ] );
    ]
