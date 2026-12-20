open Ddf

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

let draft ?(ts = 1000.) ?(op = 1) ?item ?(kind = Events.Discarded) ?src ?dest
    ?(argv = "ddf x") () : Events.draft =
  {
    ts;
    op_id = id op;
    item_id = Option.map id item;
    kind;
    src;
    dest;
    cwd = "/work";
    argv;
    detail = None;
  }

let discarded ~seq ?(ts = 1000.) ?(op = 1) ?(item = 1) ?(src = "/work/a")
    ?(dest = "/g/a") ?argv () : Events.t =
  { seq; event = draft ~ts ~op ~item ~kind:Discarded ~src ~dest ?argv () }

let later ~seq ?(ts = 2000.) ?(op = 1) ?(item = 1) kind : Events.t =
  { seq; event = draft ~ts ~op ~item ~kind () }

let project events = Ledger.project events

let statuses_of view ids =
  List.map
    (fun id ->
      match Ledger.find view id with
      | Some (i : Ledger.item) -> (id, i.status)
      | None -> Alcotest.failf "no item %s" (Ids.to_string id))
    ids

let restorable_count view = List.length (Ledger.restorable Everywhere view)
let item_ids items = List.map (fun (i : Ledger.item) -> i.item_id) items
let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected: %s" e

let write_events (store : Store.t) drafts =
  Test_support.mkdir_p (Ddf.Paths.to_string store.root);
  ok
    (Events.with_db store.db (fun db ->
         List.iter (fun d -> ok (Events.append db d)) drafts))

let read_events (store : Store.t) = ok (Events.read store.db)
let kinds_of events = List.map (fun (e : Events.t) -> e.event.kind) events

let count_kind kind events =
  List.length (List.filter (fun k -> k = kind) (kinds_of events))

let make_ctx ?env ?argv ~now dir =
  Test_support.ctx ?env ?argv ~now ~cwd:dir ~home:dir ()

let with_store ?(name = "s") f =
  Test_support.with_tmp_dir (fun dir ->
      f dir (store_at (Filename.concat dir name)))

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
  with_store (fun dir store ->
      expiry_setup dir store;
      let ctx, io = make_ctx ~argv:[ "ddf"; "list" ] ~now:5000. dir in
      let first = Ledger.load ctx store in
      Alcotest.(check (list (pair ids_t status_t)))
        "first load"
        [ (id 12, Expired); (id 11, Restorable) ]
        (statuses_of first [ id 12; id 11 ]);
      let after_first = read_events store in
      Alcotest.(check int)
        "one Observed_expired" 1
        (count_kind Observed_expired after_first);
      let second = Ledger.load ctx store in
      Alcotest.(check (list (pair ids_t status_t)))
        "second load"
        [ (id 12, Expired); (id 11, Restorable) ]
        (statuses_of second [ id 12; id 11 ]);
      Alcotest.(check int)
        "log unchanged by the second load" (List.length after_first)
        (List.length (read_events store));
      Alcotest.(check (list string)) "no notes" [] (Test_support.lines io.err))

let test_load_expiry_event_carries_the_context () =
  with_store (fun dir store ->
      expiry_setup dir store;
      let ctx, _ = make_ctx ~argv:[ "ddf"; "list"; "-a" ] ~now:5000. dir in
      ignore (Ledger.load ctx store);
      let expired =
        read_events store
        |> List.filter (fun (e : Events.t) -> e.event.kind = Observed_expired)
      in
      match expired with
      | [ { event; _ } ] ->
          (* op_id is one per invocation: the load that noticed, not the
             discard. The item_id ties the event to its item. *)
          Alcotest.(check bool)
            "op_id is the noticing invocation's, not the item's op" false
            (Ids.equal (id 2) event.op_id);
          Alcotest.(check (option ids_t)) "item_id" (Some (id 12)) event.item_id;
          Alcotest.(check (float 0.)) "ts is ctx.now" 5000. event.ts;
          Alcotest.(check string) "cwd" dir event.cwd;
          Alcotest.(check string) "argv" "ddf list -a" event.argv
      | _ -> Alcotest.fail "expected exactly one Observed_expired")

let test_load_expiry_events_share_one_op () =
  with_store (fun dir store ->
      write_events store
        [
          draft ~ts:100. ~op:1 ~item:21 ~kind:Discarded ~src:"/work/x"
            ~dest:(Filename.concat dir "missing-x")
            ();
          draft ~ts:200. ~op:2 ~item:22 ~kind:Discarded ~src:"/work/y"
            ~dest:(Filename.concat dir "missing-y")
            ();
        ];
      let ctx, _ = make_ctx ~now:5000. dir in
      ignore (Ledger.load ctx store);
      match
        read_events store
        |> List.filter (fun (e : Events.t) -> e.event.kind = Observed_expired)
      with
      | [ a; b ] ->
          Alcotest.check ids_t "same op" a.event.op_id b.event.op_id;
          Alcotest.(check bool)
            "not a discard's op" false
            (Ids.equal a.event.op_id (id 1) || Ids.equal a.event.op_id (id 2))
      | l -> Alcotest.failf "expected two expiry events, got %d" (List.length l))

let test_load_expiry_sticks_across_a_later_load_with_the_file_back () =
  with_store (fun dir store ->
      expiry_setup dir store;
      let ctx, _ = make_ctx ~now:5000. dir in
      ignore (Ledger.load ctx store);
      Test_support.write_file (Filename.concat dir "graveyard-missing") "back";
      Alcotest.(check (list (pair ids_t status_t)))
        "stays expired"
        [ (id 12, Expired); (id 11, Restorable) ]
        (statuses_of (Ledger.load ctx store) [ id 12; id 11 ]))

let test_load_leaves_non_restorable_items_alone () =
  with_store (fun dir store ->
      write_events store
        [
          draft ~op:1 ~item:1 ~src:"/work/a" ~dest:"/gone/a" ();
          draft ~op:2 ~item:1 ~kind:Restored ();
          draft ~op:3 ~item:2 ~src:"/work/b" ~dest:"/gone/b" ();
          draft ~op:3 ~item:2 ~kind:Purged ();
        ];
      let ctx, _ = make_ctx ~now:5000. dir in
      let items = Ledger.load ctx store in
      Alcotest.(check (list (pair ids_t status_t)))
        "statuses"
        [ (id 2, Purged); (id 1, Restored) ]
        (statuses_of items [ id 2; id 1 ]);
      Alcotest.(check int)
        "no Observed_expired" 0
        (count_kind Observed_expired (read_events store)))

let test_load_treats_a_dangling_symlink_as_present () =
  with_store (fun dir store ->
      let link = Filename.concat dir "graveyard-link" in
      Unix.symlink "/nonexistent/target" link;
      write_events store [ draft ~item:1 ~src:"/work/l" ~dest:link () ];
      let ctx, _ = make_ctx ~now:5000. dir in
      Alcotest.(check (list (pair ids_t status_t)))
        "restorable"
        [ (id 1, Restorable) ]
        (statuses_of (Ledger.load ctx store) [ id 1 ]);
      Alcotest.(check int)
        "no Observed_expired" 0
        (count_kind Observed_expired (read_events store)))

let test_load_expires_when_a_dest_parent_is_a_file () =
  with_store (fun dir store ->
      let blocker = Filename.concat dir "blocker" in
      Test_support.write_file blocker "x";
      write_events store
        [ draft ~item:1 ~src:"/work/a" ~dest:(Filename.concat blocker "a") () ];
      let ctx, _ = make_ctx ~now:5000. dir in
      Alcotest.(check (list (pair ids_t status_t)))
        "expired"
        [ (id 1, Expired) ]
        (statuses_of (Ledger.load ctx store) [ id 1 ]))

let test_load_keeps_an_item_restorable_when_its_dest_cannot_be_checked () =
  with_store (fun dir store ->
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
            (statuses_of (Ledger.load ctx store) [ id 1 ]);
          Alcotest.(check int)
            "no Observed_expired" 0
            (count_kind Observed_expired (read_events store))))

let test_load_skips_a_missing_db_silently_and_does_not_create_it () =
  with_store ~name:"absent" (fun dir store ->
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int) "items" 0 (restorable_count (Ledger.load ctx store));
      Alcotest.(check (list string)) "no notes" [] (Test_support.lines io.err);
      Alcotest.(check bool)
        "db not created" false
        (Test_support.exists store.db);
      Alcotest.(check bool)
        "root not created" false
        (Test_support.exists (Ddf.Paths.to_string store.root)))

let test_load_does_not_create_a_db_in_an_existing_empty_store () =
  with_store ~name:"empty" (fun dir store ->
      Test_support.mkdir_p (Ddf.Paths.to_string store.root);
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int) "items" 0 (restorable_count (Ledger.load ctx store));
      Alcotest.(check (list string)) "no notes" [] (Test_support.lines io.err);
      Alcotest.(check bool)
        "db not created" false
        (Test_support.exists store.db))

let test_load_notes_an_unreadable_store_once () =
  with_store ~name:"broken" (fun dir broken ->
      Test_support.mkdir_p broken.db;
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int)
        "no items" 0
        (restorable_count (Ledger.load ctx broken));
      let err = Test_support.lines io.err in
      Alcotest.(check (list string))
        "one report" [ "-- UNREADABLE STORE" ] (Test_support.headers err);
      Alcotest.(check bool)
        "names the store" true
        (Test_support.contains
           ~sub:(Paths.to_string broken.root)
           (Test_support.prose err)))

let test_load_notes_a_corrupt_db_once_and_leaves_it_untouched () =
  with_store ~name:"corrupt" (fun dir store ->
      Test_support.write_file store.db "not a database\n";
      let ctx, io = make_ctx ~now:5000. dir in
      Alcotest.(check int) "items" 0 (restorable_count (Ledger.load ctx store));
      Alcotest.(check int)
        "one report" 1
        (List.length Test_support.(headers (lines io.err)));
      Alcotest.(check string)
        "file untouched" "not a database\n"
        (Test_support.read_file store.db))

let items_of events = Ledger.of_events events

let test_project_skips_a_path_that_is_not_normalized () =
  Alcotest.(check int)
    "items" 0
    (List.length
       (Ledger.project
          [
            discarded ~seq:1 ~dest:"/g/graveyard/0000000000000001/.." ();
            discarded ~seq:2 ~item:2 ~src:"relative" ();
          ]))

let test_restorable_scope_tests_the_item_src () =
  let view =
    Ledger.of_events [ discarded ~seq:1 ~src:"/work/proj/dist" ~dest:"/g" () ]
  in
  let check name dir expected =
    Alcotest.(check int)
      name
      (if expected then 1 else 0)
      (List.length (Ledger.restorable (Under (Test_support.path dir)) view))
  in
  check "parent dir" "/work/proj" true;
  check "src itself" "/work/proj/dist" true;
  check "grandparent" "/work" true;
  check "root" "/" true;
  check "sibling dir sharing a name prefix" "/work/pro" false;
  check "child of the item" "/work/proj/dist/sub" false;
  check "elsewhere" "/other" false;
  Alcotest.(check int)
    "everywhere" 1
    (List.length (Ledger.restorable Everywhere view))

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
        Ledger.resolve_target
          ~cwd:(Test_support.path (Filename.concat dir "proj"))
          items "abcd"
      with
      | Ids.Unique (Item i) ->
          Alcotest.check ids_t "id match wins" (id 0xabcd1) i.item_id
      | _ -> Alcotest.fail "expected Unique Item")

let test_resolve_target_treats_an_argument_with_a_slash_as_a_path () =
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
      List.iter
        (fun arg ->
          match
            Ledger.resolve_target
              ~cwd:(Test_support.path (Filename.concat dir "proj"))
              items arg
          with
          | Ids.Unique (Item i) ->
              Alcotest.check ids_t ("path match for " ^ arg) (id 2) i.item_id
          | _ -> Alcotest.fail ("expected the path item for " ^ arg))
        [ "./abcd"; "abcd/"; "../proj/abcd" ])

let test_resolve_target_resolves_a_relative_path () =
  path_fixture (fun dir ->
      let items =
        items_of [ discarded ~seq:1 ~item:5 ~src:(src_in dir "dist") () ]
      in
      let cwd = Filename.concat dir "proj" in
      List.iter
        (fun arg ->
          match
            Ledger.resolve_target ~cwd:(Test_support.path cwd) items arg
          with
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
        Ledger.resolve_target
          ~cwd:(Test_support.path (Filename.concat dir "proj"))
          items "dist"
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
      match
        Ledger.resolve_target ~cwd:(Test_support.path dir) items "link/dist"
      with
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
        match Ledger.resolve_target ~cwd:(Test_support.path cwd) items arg with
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

let spec_status : Events.kind -> Ledger.status option = function
  | Discarded | Restore_failed -> Some Restorable
  | Restored -> Some Restored
  | Purged -> Some Purged
  | Observed_expired -> Some Expired
  | Discard_failed | Gc_ran -> None

let project_model (events : Events.t list) =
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
                src = Test_support.path src;
                dest = Test_support.path dest;
                discarded_at = e.event.ts;
                argv = e.event.argv;
                status = latest;
              } )
      | _ -> None)
  |> List.sort (fun (sa, (a : Ledger.item)) (sb, b) ->
      compare (b.discarded_at, sb) (a.discarded_at, sa))
  |> List.map snd

let project_matches_the_model =
  Test_support.qcheck "project matches the spec model for any history"
    one_store_gen ~print:print_history (fun events ->
      Ledger.project events = project_model events)

let key (i : Ledger.item) = i.item_id

let rec non_increasing = function
  | a :: (b :: _ as rest) -> a >= b && non_increasing rest
  | _ -> true

let ops_partition_items_by_op_and_store =
  Test_support.qcheck "ops partition items by op, newest op first" one_store_gen
    ~print:print_history (fun events ->
      let items = project events in
      let ops = Ledger.ops items in
      let op_key (o : Ledger.op) = o.op_id in
      let same_op o (i : Ledger.item) = i.op_id = op_key o in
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
      let items = Ledger.project events in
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
      let items = Ledger.project events in
      let view = Ledger.of_events events in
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
      match
        ( Ledger.resolve_target ~cwd:(Test_support.path "/work") view prefix,
          expected )
      with
      | Ids.Missing, [] -> true
      | Ids.Unique t, [ e ] -> t = e
      | Ids.Ambiguous found, _ :: _ :: _ ->
          List.sort compare (List.map target_view found)
          = List.sort compare (List.map target_view expected)
      | _ -> false)

let cwds = [ "/"; "/work"; "/work/a"; "/work/b"; "/elsewhere"; "/nowhere" ]

let next_undo_model scope items =
  let in_scope (i : Ledger.item) =
    match scope with
    | Ledger.Everywhere -> true
    | Under dir -> Paths.is_under ~root:dir i.src
  in
  Ledger.ops items
  |> List.find_map (fun (o : Ledger.op) ->
      let live =
        List.filter (fun (i : Ledger.item) -> i.status = Restorable) o.items
      in
      if List.exists in_scope live then Some { o with items = live } else None)

let scope_gen =
  G.(
    oneof
      [
        return Ledger.Everywhere;
        map (fun dir -> Ledger.Under (Test_support.path dir)) (oneof_list cwds);
      ])

let print_scope = function
  | Ledger.Everywhere -> "Everywhere"
  | Under dir -> "Under " ^ Paths.to_string dir

let next_undo_matches_the_model =
  Test_support.qcheck
    "next_undo is the newest op with a restorable item in scope"
    G.(pair one_store_gen scope_gen)
    ~print:(fun (h, scope) -> print_history h ^ "\n" ^ print_scope scope)
    (fun (events, scope) ->
      Ledger.next_undo scope (Ledger.of_events events)
      = next_undo_model scope (project events))

let restored_event ~seq (i : Ledger.item) : Events.t =
  {
    seq;
    event =
      {
        (draft ~kind:Restored ()) with
        op_id = i.op_id;
        item_id = Some i.item_id;
      };
  }

let undo_walks_the_stack_newest_first =
  Test_support.qcheck "repeated undo visits each live op once, newest first"
    one_store_gen ~print:print_history (fun events ->
      let rec walk fuel events acc =
        match Ledger.next_undo Everywhere (Ledger.of_events events) with
        | None -> List.rev acc
        | Some _ when fuel = 0 -> List.rev acc
        | Some op ->
            let next = 1 + List.length events in
            let restored =
              List.mapi (fun k i -> restored_event ~seq:(next + k) i) op.items
            in
            walk (fuel - 1) (events @ restored) (op.op_id :: acc)
      in
      let items = project events in
      let live =
        Ledger.ops items
        |> List.filter (fun (o : Ledger.op) ->
            List.exists (fun (i : Ledger.item) -> i.status = Restorable) o.items)
        |> List.map (fun (o : Ledger.op) -> o.op_id)
      in
      walk (List.length items) events [] = live)

let () =
  Test_support.run "Ledger"
    [
      ("project", [ project_matches_the_model ]);
      ( "load",
        [
          Alcotest.test_case "one load's expiry events share one op" `Quick
            test_load_expiry_events_share_one_op;
          Alcotest.test_case
            "appends Observed_expired once, not on a second load" `Quick
            test_load_appends_observed_expired_once;
          Alcotest.test_case "the expiry event carries ctx cwd, argv, now"
            `Quick test_load_expiry_event_carries_the_context;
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
          Alcotest.test_case "an unreadable store gets one note and no items"
            `Quick test_load_notes_an_unreadable_store_once;
          Alcotest.test_case "a corrupt db gets one note and stays untouched"
            `Quick test_load_notes_a_corrupt_db_once_and_leaves_it_untouched;
        ] );
      ("ops", [ ops_partition_items_by_op_and_store ]);
      ( "restorable",
        [
          Alcotest.test_case "a scope tests the item src" `Quick
            test_restorable_scope_tests_the_item_src;
          Alcotest.test_case "project skips a path that is not normalized"
            `Quick test_project_skips_a_path_that_is_not_normalized;
        ] );
      ( "resolve_target",
        [
          resolve_target_finds_every_id_prefix;
          Alcotest.test_case "prefers an ID over a path" `Quick
            test_resolve_target_prefers_an_id_over_a_path;
          Alcotest.test_case "an argument with a slash is only a path" `Quick
            test_resolve_target_treats_an_argument_with_a_slash_as_a_path;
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
