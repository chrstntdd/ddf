open Ddf
module Ts = Test_support

let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected: %s" e
let now0 = 1_700_000_000.
let id s = Option.get (Ids.of_string s)

let exit_t =
  Alcotest.testable
    (fun fmt c -> Format.pp_print_int fmt (Ctx.Exit_code.to_int c))
    ( = )

let check_exit label expected actual =
  Alcotest.check exit_t label expected actual

let check_exists label expected path =
  Alcotest.(check bool) label expected (Ts.exists path)

let record (store : Store.t) drafts =
  Ts.mkdir_p (Ddf.Paths.to_string store.root);
  ok
    (Events.with_db store.db (fun db ->
         List.iter (fun d -> ok (Events.append db d)) drafts))

let events (store : Store.t) = ok (Events.read store.db)

let purged_ids store =
  events store
  |> List.filter_map (fun (e : Events.t) ->
      if e.event.kind = Purged then Option.map Ids.to_string e.event.item_id
      else None)

let draft ~op ?item ?src ?dest ?detail ~ts kind : Events.draft =
  {
    ts;
    op_id = id op;
    item_id = Option.map id item;
    kind;
    src;
    dest;
    cwd = "/work";
    argv = "ddf x";
    detail;
  }

type planted = { dir : string; src : string }

let plant ?(ts = now0) ?src (store : Store.t) ~op ~item =
  let dir = Filename.concat (Ddf.Paths.to_string store.graveyard) item in
  let dest = Filename.concat dir "payload" in
  Ts.write_file (Filename.concat dest "a.txt") "a";
  Ts.write_file (Filename.concat dest "sub/b.txt") "b";
  let src = Option.value src ~default:("/work/" ^ item) in
  record store [ draft ~op ~item ~src ~dest ~ts Discarded ];
  { dir; src }

let with_env f =
  Ts.with_tmp_dir (fun dir ->
      let store = Store.of_root Store.Env (Filename.concat dir "store") in
      Ts.mkdir_p (Ddf.Paths.to_string store.graveyard);
      f dir store)

let run ?(now = now0) ?(tty = false) ?(input = []) ?(yes = false)
    ?(anywhere = false) ~env ~cwd targets =
  let ctx, io =
    Ts.ctx ~env ~now ~stdin_tty:tty ~input ~cwd ~home:cwd
      ~argv:[ "ddf"; "purge" ] ()
  in
  let code = Cmd_purge.run ctx ~yes ~anywhere targets in
  (code, Ts.lines io.out, Ts.lines io.err)

let env_of (store : Store.t) = [ ("DDF_HOME", Ddf.Paths.to_string store.root) ]
let string_list = Alcotest.(list string)

let contains haystack needle =
  let n = String.length needle in
  let rec at i =
    i + n <= String.length haystack
    && (String.sub haystack i n = needle || at (i + 1))
  in
  at 0

let ids_a = "aaaaaaaaaaaaaaa1"
let ids_b = "bbbbbbbbbbbbbbb2"
let item_1 = "1111111111111111"
let item_2 = "2222222222222222"
let item_3 = "3333333333333333"

let two_ops_in_one_store f =
  with_env (fun dir store ->
      let p1 = plant store ~op:ids_a ~item:item_1 ~src:(dir ^ "/one.txt") in
      let p2 = plant store ~op:ids_a ~item:item_2 ~src:(dir ^ "/two.txt") in
      let p3 = plant store ~op:ids_b ~item:item_3 ~src:(dir ^ "/three.txt") in
      f dir store (p1.dir, p2.dir, p3.dir))

let without_tty_and_without_yes_nothing_is_deleted () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, out, err = run ~env:(env_of store) ~cwd:dir [] in
      check_exit "refused" `Failed code;
      Alcotest.check string_list "stdout" [] out;
      Alcotest.check string_list "message"
        [
          "-- CONFIRMATION NEEDED";
          "";
          "A purge deletes items for good, so I ask first. I cannot ask here \
           because stdin";
          "is not a terminal.";
          "";
          "Hint: To purge without asking, run:";
          "";
          "    ddf purge -y";
          "";
        ]
        err;
      List.iter (check_exists "kept" true) [ d1; d2; d3 ];
      Alcotest.check string_list "nothing logged" [] (purged_ids store))

let nothing_to_purge_needs_no_confirmation () =
  with_env (fun dir store ->
      let code, _, _ = run ~env:(env_of store) ~cwd:dir [] in
      check_exit "ok on an empty store" `Ok code)

let answering_no_on_a_tty_deletes_nothing () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, err =
        run ~tty:true ~input:[ "n" ] ~env:(env_of store) ~cwd:dir []
      in
      check_exit "failed" `Failed code;
      Alcotest.(check bool)
        "question names counts" true
        (List.mem "permanently delete 3 items from 2 ops? [y/N]" err);
      List.iter (check_exists "kept" true) [ d1; d2; d3 ];
      Alcotest.check string_list "nothing logged" [] (purged_ids store))

let end_of_input_on_a_tty_deletes_nothing () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, _ = run ~tty:true ~env:(env_of store) ~cwd:dir [] in
      check_exit "failed" `Failed code;
      List.iter (check_exists "kept" true) [ d1; d2; d3 ])

let answering_yes_on_a_tty_purges () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, out, err =
        run ~tty:true ~input:[ "y" ] ~env:(env_of store) ~cwd:dir []
      in
      check_exit "ok" `Ok code;
      Alcotest.check string_list "stdout" [] out;
      Alcotest.(check bool) "summary" true (List.mem "purged 3 items" err);
      List.iter (check_exists "removed" false) [ d1; d2; d3 ])

let yes_skips_the_prompt_on_a_tty () =
  two_ops_in_one_store (fun dir store (d1, _, _) ->
      let code, _, err =
        run ~tty:true ~yes:true ~env:(env_of store) ~cwd:dir []
      in
      check_exit "ok" `Ok code;
      Alcotest.(check bool)
        "no question" false
        (List.exists (fun l -> String.ends_with ~suffix:"[y/N]" l) err);
      check_exists "removed" false d1)

let yes_purges_restorable_items_under_cwd_then_anywhere () =
  Ts.with_tmp_dir (fun dir ->
      let work = Filename.concat dir "work" in
      let global = Store.of_root Store.Global (Filename.concat dir "xdg/ddf") in
      Ts.mkdir_p (Paths.to_string global.graveyard);
      let here =
        plant global ~op:ids_a ~item:item_1 ~src:(work ^ "/in-scope")
      in
      let far =
        plant global ~op:ids_b ~item:item_2 ~src:"/somewhere/else/entirely"
      in
      let restored =
        plant global ~op:ids_b ~item:item_3 ~src:(work ^ "/restored")
      in
      record global
        [ draft ~op:ids_a ~item:item_3 ~src:restored.src ~ts:now0 Restored ];
      Ts.mkdir_p restored.dir;
      let env = [ ("XDG_DATA_HOME", Filename.concat dir "xdg") ] in
      let code, _, err = run ~yes:true ~env ~cwd:work [] in
      check_exit "ok" `Ok code;
      Alcotest.check string_list "scoped summary" [ "purged 1 item" ] err;
      check_exists "in-scope removed" false here.dir;
      check_exists "elsewhere kept" true far.dir;
      let code, _, err = run ~yes:true ~anywhere:true ~env ~cwd:work [] in
      check_exit "anywhere ok" `Ok code;
      Alcotest.check string_list "anywhere summary" [ "purged 1 item" ] err;
      check_exists "elsewhere removed" false far.dir;
      check_exists "restored item untouched" true restored.dir;
      Alcotest.check string_list "log" [ item_1; item_2 ]
        (List.sort compare (purged_ids global)))

let an_op_prefix_purges_only_that_operations_items () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, err =
        run ~yes:true ~env:(env_of store) ~cwd:dir [ String.sub ids_a 0 6 ]
      in
      check_exit "ok" `Ok code;
      Alcotest.check string_list "summary" [ "purged 2 items" ] err;
      check_exists "first removed" false d1;
      check_exists "second removed" false d2;
      check_exists "other op kept" true d3)

let an_item_prefix_purges_only_that_item () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, err =
        run ~yes:true ~env:(env_of store) ~cwd:dir [ String.sub item_2 0 4 ]
      in
      check_exit "ok" `Ok code;
      Alcotest.check string_list "summary" [ "purged 1 item" ] err;
      check_exists "chosen removed" false d2;
      check_exists "sibling kept" true d1;
      check_exists "other op kept" true d3)

let a_path_purges_only_the_item_discarded_from_it () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, _ =
        run ~yes:true ~env:(env_of store) ~cwd:dir [ "three.txt" ]
      in
      check_exit "ok" `Ok code;
      check_exists "chosen removed" false d3;
      check_exists "others kept" true d1;
      check_exists "others kept" true d2)

let overlapping_targets_purge_each_item_once () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, err =
        run ~yes:true ~env:(env_of store) ~cwd:dir
          [ String.sub ids_a 0 6; "one.txt"; String.sub item_1 0 4 ]
      in
      check_exit "ok" `Ok code;
      Alcotest.check string_list "summary" [ "purged 2 items" ] err;
      Alcotest.(check int) "logged once each" 2 (List.length (purged_ids store));
      check_exists "removed" false d1;
      check_exists "removed" false d2;
      check_exists "kept" true d3)

let an_ambiguous_target_deletes_nothing () =
  with_env (fun dir store ->
      let p1 = plant store ~op:"abcd000000000001" ~item:item_1 in
      let p2 = plant store ~op:"abcd000000000002" ~item:item_2 in
      let code, _, err =
        run ~yes:true ~env:(env_of store) ~cwd:dir [ item_1; "abcd" ]
      in
      check_exit "failed" `Failed code;
      Alcotest.(check bool)
        "names both candidates" true
        (List.exists
           (fun l -> String.ends_with ~suffix:"abcd000000000001" l)
           err
        && List.exists
             (fun l -> String.ends_with ~suffix:"abcd000000000002" l)
             err);
      check_exists "valid target kept too" true p1.dir;
      check_exists "kept" true p2.dir;
      Alcotest.check string_list "nothing logged" [] (purged_ids store))

let an_unknown_target_deletes_nothing () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      List.iter
        (fun bad ->
          let code, _, err =
            run ~yes:true ~env:(env_of store) ~cwd:dir [ "one.txt"; bad ]
          in
          check_exit ("failed for " ^ bad) `Failed code;
          Alcotest.(check bool)
            "names the target" true
            (List.exists (fun l -> contains l ("'" ^ bad ^ "'")) err))
        [ "ffffffff"; "no-such-file" ];
      List.iter (check_exists "kept" true) [ d1; d2; d3 ];
      Alcotest.check string_list "nothing logged" [] (purged_ids store))

let a_target_that_is_not_restorable_is_unknown () =
  with_env (fun dir store ->
      let p = plant store ~op:ids_a ~item:item_1 in
      record store [ draft ~op:ids_b ~item:item_1 ~src:p.src ~ts:now0 Restored ];
      let code, _, _ =
        run ~yes:true ~env:(env_of store) ~cwd:dir [ String.sub item_1 0 4 ]
      in
      check_exit "failed" `Failed code;
      check_exists "kept" true p.dir)

let nothing_to_purge_is_a_success () =
  with_env (fun dir store ->
      let code, out, err = run ~yes:true ~env:(env_of store) ~cwd:dir [] in
      check_exit "ok" `Ok code;
      Alcotest.check string_list "stdout" [] out;
      Alcotest.check string_list "message"
        [ "nothing to purge under " ^ dir ]
        err)

let nothing_to_purge_does_not_prompt_on_a_tty () =
  with_env (fun dir store ->
      let code, _, err =
        run ~tty:true ~anywhere:true ~env:(env_of store) ~cwd:dir []
      in
      check_exit "ok" `Ok code;
      Alcotest.check string_list "message" [ "nothing to purge" ] err)

let a_store_that_does_not_exist_has_nothing_to_purge () =
  Ts.with_tmp_dir (fun dir ->
      let env = [ ("DDF_HOME", Filename.concat dir "never-created") ] in
      let code, _, _ = run ~yes:true ~anywhere:true ~env ~cwd:dir [] in
      check_exit "ok" `Ok code;
      check_exists "store not created" false
        (Filename.concat dir "never-created"))

let one_failing_item_is_reported_and_the_rest_are_purged () =
  with_env (fun dir store ->
      let outside = Filename.concat dir "outside/victim.txt" in
      Ts.write_file outside "keep";
      record store
        [
          draft ~op:ids_a ~item:item_1 ~src:(dir ^ "/crafted.txt") ~dest:outside
            ~ts:now0 Discarded;
        ];
      let good = plant store ~op:ids_b ~item:item_2 in
      let code, _, err =
        run ~yes:true ~anywhere:true ~env:(env_of store) ~cwd:dir []
      in
      check_exit "failed" `Failed code;
      Alcotest.(check bool) "summary" true (List.mem "purged 1 item" err);
      Alcotest.(check bool)
        "names the failing item" true
        (List.mem "-- CANNOT PURGE" err);
      check_exists "victim kept" true outside;
      check_exists "good item removed" false good.dir)

let discard_with_home ~cwd ~home_var paths =
  let ctx, _ =
    Ts.ctx
      ~env:[ ("DDF_HOME", home_var) ]
      ~cwd ~home:cwd ~argv:("ddf" :: paths) ()
  in
  Cmd_discard.run ctx ~force:false paths

let a_store_named_two_ways_purges_its_items () =
  Ts.with_tmp_dir (fun dir ->
      Ts.write_file (Filename.concat dir "a") "a";
      check_exit "discarded" `Ok
        (discard_with_home ~cwd:dir ~home_var:"./s" [ "a" ]);
      let code, _, err =
        run ~yes:true ~anywhere:true ~env:[ ("DDF_HOME", "s") ] ~cwd:dir []
      in
      check_exit "purged" `Ok code;
      Alcotest.check string_list "no report" [] (Ts.headers err);
      Alcotest.check string_list "graveyard is empty" []
        (Sys.readdir (Filename.concat dir "s/graveyard")
        |> Array.to_list
        |> List.filter (fun n -> not (String.starts_with ~prefix:"." n))))

(* One purge is one invocation: the purges and the expiry it notices while
   loading share one op. *)
let test_purge_writes_one_op () =
  with_env (fun dir store ->
      ignore (plant store ~op:"aaaa000000000001" ~item:"1000000000000001");
      record store
        [
          draft ~op:"aaaa000000000002" ~item:"2000000000000002"
            ~src:"/work/gone"
            ~dest:
              (Filename.concat
                 (Ddf.Paths.to_string store.graveyard)
                 "2000000000000002/gone")
            ~ts:now0 Discarded;
        ];
      let before = List.length (events store) in
      ignore (run ~yes:true ~anywhere:true ~env:(env_of store) ~cwd:dir []);
      let written = List.filteri (fun i _ -> i >= before) (events store) in
      Alcotest.(check (list string))
        "kinds written"
        [ "observed_expired"; "purged" ]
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
  Test_support.run "Purge"
    [
      ( "confirmation",
        [
          case "no tty and no -y exits 1 and deletes nothing"
            without_tty_and_without_yes_nothing_is_deleted;
          case "nothing to purge needs no confirmation"
            nothing_to_purge_needs_no_confirmation;
          case "answering no on a tty exits 1 and deletes nothing"
            answering_no_on_a_tty_deletes_nothing;
          case "end of input on a tty deletes nothing"
            end_of_input_on_a_tty_deletes_nothing;
          case "answering yes on a tty purges" answering_yes_on_a_tty_purges;
          case "-y skips the prompt on a tty" yes_skips_the_prompt_on_a_tty;
        ] );
      ( "selection",
        [
          case "-y purges items under cwd, then --anywhere the rest"
            yes_purges_restorable_items_under_cwd_then_anywhere;
          case "an op prefix purges only that operation's items"
            an_op_prefix_purges_only_that_operations_items;
          case "an item prefix purges only that item"
            an_item_prefix_purges_only_that_item;
          case "a path purges only the item discarded from it"
            a_path_purges_only_the_item_discarded_from_it;
          case "overlapping targets purge each item once"
            overlapping_targets_purge_each_item_once;
          case "an ambiguous target deletes nothing"
            an_ambiguous_target_deletes_nothing;
          case "an unknown target deletes nothing"
            an_unknown_target_deletes_nothing;
          case "a target that is not restorable is unknown"
            a_target_that_is_not_restorable_is_unknown;
        ] );
      ( "outcomes",
        [
          Alcotest.test_case "a purge writes one op" `Quick
            test_purge_writes_one_op;
          case "nothing to purge is a success" nothing_to_purge_is_a_success;
          case "nothing to purge does not prompt on a tty"
            nothing_to_purge_does_not_prompt_on_a_tty;
          case "a store that does not exist has nothing to purge"
            a_store_that_does_not_exist_has_nothing_to_purge;
          case "one failing item is reported and the rest are purged"
            one_failing_item_is_reported_and_the_rest_are_purged;
          case "a store named two ways purges its items"
            a_store_named_two_ways_purges_its_items;
        ] );
    ]
