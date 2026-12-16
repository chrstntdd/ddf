open Lib
module Ts = Test_support

let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected: %s" e
let day = 86_400.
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
  Ts.mkdir_p store.root;
  ok
    (Events.with_db store.db (fun db ->
         List.iter (fun d -> ok (Events.append db d)) drafts))

let events (store : Store.t) = ok (Events.with_db store.db Events.all)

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
    actor = "user";
    cwd = "/work";
    argv = "ddf x";
    detail;
  }

type planted = { dir : string; src : string }

let plant ?(ts = now0) ?src (store : Store.t) ~op ~item =
  let dir = Filename.concat store.graveyard item in
  let dest = Filename.concat dir "payload" in
  Ts.write_file (Filename.concat dest "a.txt") "a";
  Ts.write_file (Filename.concat dest "sub/b.txt") "b";
  let src = Option.value src ~default:("/work/" ^ item) in
  record store [ draft ~op ~item ~src ~dest ~ts Discarded ];
  { dir; src }

let with_env f =
  Ts.with_tmp_dir (fun dir ->
      let store = Store.of_root Store.Env (Filename.concat dir "store") in
      Ts.mkdir_p store.graveyard;
      f dir store)

let run ?(now = now0) ?(tty = false) ?(input = []) ?(yes = false)
    ?(expired_only = false) ?(quiet = false) ~env ~cwd targets =
  let ctx, io =
    Ts.ctx ~env ~now ~stdin_tty:tty ~input ~cwd ~home:cwd
      ~argv:[ "ddf"; "purge" ] ()
  in
  let code = Cmd_purge.run ctx ~yes ~expired_only ~quiet targets in
  (code, Ts.lines io.out, Ts.lines io.err)

let env_of (store : Store.t) = [ ("DDF_HOME", store.root) ]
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
      check_exit "usage error" Usage code;
      Alcotest.check string_list "stdout" [] out;
      Alcotest.check string_list "message"
        [
          "-- CONFIRMATION NEEDED";
          "";
          "A purge deletes items for good, so I ask first. I cannot ask here \
           because stdin";
          "is not a terminal.";
          "";
          "Hint: Pass -y to purge without asking.";
          "";
        ]
        err;
      List.iter (check_exists "kept" true) [ d1; d2; d3 ];
      Alcotest.check string_list "nothing logged" [] (purged_ids store))

let usage_error_does_not_depend_on_what_is_stored () =
  with_env (fun dir store ->
      let code, _, _ = run ~env:(env_of store) ~cwd:dir [] in
      check_exit "usage error on an empty store" Usage code)

let answering_no_on_a_tty_deletes_nothing () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, err =
        run ~tty:true ~input:[ "n" ] ~env:(env_of store) ~cwd:dir []
      in
      check_exit "failed" Failed code;
      Alcotest.(check bool)
        "question names counts" true
        (List.mem "permanently delete 3 items from 2 ops? [y/N]" err);
      List.iter (check_exists "kept" true) [ d1; d2; d3 ];
      Alcotest.check string_list "nothing logged" [] (purged_ids store))

let end_of_input_on_a_tty_deletes_nothing () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, _ = run ~tty:true ~env:(env_of store) ~cwd:dir [] in
      check_exit "failed" Failed code;
      List.iter (check_exists "kept" true) [ d1; d2; d3 ])

let answering_yes_on_a_tty_purges () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, out, err =
        run ~tty:true ~input:[ "y" ] ~env:(env_of store) ~cwd:dir []
      in
      check_exit "ok" Ok code;
      Alcotest.check string_list "stdout" [] out;
      Alcotest.(check bool) "summary" true (List.mem "purged 3 items" err);
      List.iter (check_exists "removed" false) [ d1; d2; d3 ])

let yes_skips_the_prompt_on_a_tty () =
  two_ops_in_one_store (fun dir store (d1, _, _) ->
      let code, _, err =
        run ~tty:true ~yes:true ~env:(env_of store) ~cwd:dir []
      in
      check_exit "ok" Ok code;
      Alcotest.(check bool)
        "no question" false
        (List.exists (fun l -> String.ends_with ~suffix:"[y/N]" l) err);
      check_exists "removed" false d1)

let yes_purges_every_restorable_item_across_two_stores () =
  Ts.with_tmp_dir (fun dir ->
      let work = Filename.concat dir "work" in
      let local = Store.of_root Store.Local (Filename.concat work ".ddf") in
      let global = Store.of_root Store.Global (Filename.concat dir "xdg/ddf") in
      List.iter (fun (s : Store.t) -> Ts.mkdir_p s.graveyard) [ local; global ];
      let l1 = plant local ~op:ids_a ~item:item_1 ~src:(work ^ "/in-scope") in
      let g1 =
        plant global ~op:ids_b ~item:item_2 ~src:"/somewhere/else/entirely"
      in
      let restored = plant global ~op:ids_b ~item:item_3 in
      record global
        [ draft ~op:ids_a ~item:item_3 ~src:restored.src ~ts:now0 Restored ];
      Ts.mkdir_p restored.dir;
      let env = [ ("XDG_DATA_HOME", Filename.concat dir "xdg") ] in
      let code, _, err = run ~yes:true ~env ~cwd:work [] in
      check_exit "ok" Ok code;
      Alcotest.check string_list "summary" [ "purged 2 items" ] err;
      check_exists "local removed" false l1.dir;
      check_exists "global removed" false g1.dir;
      check_exists "restored item untouched" true restored.dir;
      Alcotest.check string_list "local log" [ item_1 ] (purged_ids local);
      Alcotest.check string_list "global log" [ item_2 ] (purged_ids global))

let an_op_prefix_purges_only_that_operations_items () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, err =
        run ~yes:true ~env:(env_of store) ~cwd:dir [ String.sub ids_a 0 6 ]
      in
      check_exit "ok" Ok code;
      Alcotest.check string_list "summary" [ "purged 2 items" ] err;
      check_exists "first removed" false d1;
      check_exists "second removed" false d2;
      check_exists "other op kept" true d3)

let an_item_prefix_purges_only_that_item () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, err =
        run ~yes:true ~env:(env_of store) ~cwd:dir [ String.sub item_2 0 4 ]
      in
      check_exit "ok" Ok code;
      Alcotest.check string_list "summary" [ "purged 1 item" ] err;
      check_exists "chosen removed" false d2;
      check_exists "sibling kept" true d1;
      check_exists "other op kept" true d3)

let a_path_purges_only_the_item_discarded_from_it () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, _ =
        run ~yes:true ~env:(env_of store) ~cwd:dir [ "three.txt" ]
      in
      check_exit "ok" Ok code;
      check_exists "chosen removed" false d3;
      check_exists "others kept" true d1;
      check_exists "others kept" true d2)

let overlapping_targets_purge_each_item_once () =
  two_ops_in_one_store (fun dir store (d1, d2, d3) ->
      let code, _, err =
        run ~yes:true ~env:(env_of store) ~cwd:dir
          [ String.sub ids_a 0 6; "one.txt"; String.sub item_1 0 4 ]
      in
      check_exit "ok" Ok code;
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
      check_exit "failed" Failed code;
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
          check_exit ("failed for " ^ bad) Failed code;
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
      check_exit "failed" Failed code;
      check_exists "kept" true p.dir)

let expired_mode_purges_old_items_and_prints_nothing_when_quiet () =
  with_env (fun dir store ->
      let old = plant store ~ts:(now0 -. (4. *. day)) ~op:ids_a ~item:item_1 in
      let young = plant store ~ts:(now0 -. day) ~op:ids_b ~item:item_2 in
      let code, out, err =
        run ~expired_only:true ~quiet:true ~env:(env_of store) ~cwd:dir []
      in
      check_exit "ok" Ok code;
      Alcotest.check string_list "stdout" [] out;
      Alcotest.check string_list "stderr" [] err;
      check_exists "old removed" false old.dir;
      check_exists "young kept" true young.dir)

let expired_mode_reports_the_count_unless_quiet () =
  with_env (fun dir store ->
      ignore (plant store ~ts:(now0 -. (4. *. day)) ~op:ids_a ~item:item_1);
      let code, _, err =
        run ~expired_only:true ~env:(env_of store) ~cwd:dir []
      in
      check_exit "ok" Ok code;
      Alcotest.check string_list "summary" [ "purged 1 item" ] err)

let expired_mode_never_prompts () =
  with_env (fun dir store ->
      let old = plant store ~ts:(now0 -. (4. *. day)) ~op:ids_a ~item:item_1 in
      let code, _, err =
        run ~tty:true ~expired_only:true ~env:(env_of store) ~cwd:dir []
      in
      check_exit "ok" Ok code;
      Alcotest.(check bool)
        "no question" false
        (List.exists (fun l -> String.ends_with ~suffix:"[y/N]" l) err);
      check_exists "old removed" false old.dir)

let expired_mode_with_targets_is_a_usage_error () =
  two_ops_in_one_store (fun dir store (d1, _, _) ->
      let code, _, err =
        run ~expired_only:true ~env:(env_of store) ~cwd:dir [ "one.txt" ]
      in
      check_exit "usage" Usage code;
      Alcotest.check string_list "report"
        [
          "-- CONFLICTING OPTIONS";
          "";
          "--expired purges everything older than 3 days, so it does not take \
           targets.";
          "";
        ]
        err;
      check_exists "kept" true d1)

let nothing_to_purge_is_a_success () =
  with_env (fun dir store ->
      let code, out, err = run ~yes:true ~env:(env_of store) ~cwd:dir [] in
      check_exit "ok" Ok code;
      Alcotest.check string_list "stdout" [] out;
      Alcotest.check string_list "message" [ "nothing to purge" ] err)

let nothing_to_purge_does_not_prompt_on_a_tty () =
  with_env (fun dir store ->
      let code, _, err = run ~tty:true ~env:(env_of store) ~cwd:dir [] in
      check_exit "ok" Ok code;
      Alcotest.check string_list "message" [ "nothing to purge" ] err)

let a_store_that_does_not_exist_has_nothing_to_purge () =
  Ts.with_tmp_dir (fun dir ->
      let env = [ ("DDF_HOME", Filename.concat dir "never-created") ] in
      let code, _, err = run ~yes:true ~env ~cwd:dir [] in
      check_exit "ok" Ok code;
      Alcotest.check string_list "message" [ "nothing to purge" ] err;
      check_exists "store not created" false
        (Filename.concat dir "never-created");
      let code, _, err = run ~expired_only:true ~quiet:true ~env ~cwd:dir [] in
      check_exit "expired ok" Ok code;
      Alcotest.check string_list "expired is silent" [] err;
      check_exists "store still not created" false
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
      let code, _, err = run ~yes:true ~env:(env_of store) ~cwd:dir [] in
      check_exit "failed" Failed code;
      Alcotest.(check bool) "summary" true (List.mem "purged 1 item" err);
      Alcotest.(check bool)
        "names the failing item" true
        (List.mem "-- CANNOT PURGE" err);
      check_exists "victim kept" true outside;
      check_exists "good item removed" false good.dir)

let quiet_hides_the_summary_but_not_failures () =
  with_env (fun dir store ->
      let outside = Filename.concat dir "outside/victim.txt" in
      Ts.write_file outside "keep";
      record store
        [
          draft ~op:ids_a ~item:item_1 ~src:(dir ^ "/crafted.txt") ~dest:outside
            ~ts:now0 Discarded;
        ];
      ignore (plant store ~op:ids_b ~item:item_2);
      let code, _, err =
        run ~yes:true ~quiet:true ~env:(env_of store) ~cwd:dir []
      in
      check_exit "failed" Failed code;
      Alcotest.(check (list string))
        "only the failure report" [ "-- CANNOT PURGE" ] (Ts.headers err);
      Alcotest.(check bool)
        "no summary" false
        (List.exists (String.starts_with ~prefix:"purged") err))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "Purge"
    [
      ( "confirmation",
        [
          case "no tty and no -y exits 2 and deletes nothing"
            without_tty_and_without_yes_nothing_is_deleted;
          case "the usage error does not depend on what is stored"
            usage_error_does_not_depend_on_what_is_stored;
          case "answering no on a tty exits 1 and deletes nothing"
            answering_no_on_a_tty_deletes_nothing;
          case "end of input on a tty deletes nothing"
            end_of_input_on_a_tty_deletes_nothing;
          case "answering yes on a tty purges" answering_yes_on_a_tty_purges;
          case "-y skips the prompt on a tty" yes_skips_the_prompt_on_a_tty;
        ] );
      ( "selection",
        [
          case "-y purges every restorable item across two stores"
            yes_purges_every_restorable_item_across_two_stores;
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
      ( "expired",
        [
          case "--expired --quiet purges old items and prints nothing"
            expired_mode_purges_old_items_and_prints_nothing_when_quiet;
          case "--expired reports the count unless quiet"
            expired_mode_reports_the_count_unless_quiet;
          case "--expired never prompts" expired_mode_never_prompts;
          case "--expired with targets is a usage error"
            expired_mode_with_targets_is_a_usage_error;
        ] );
      ( "outcomes",
        [
          case "nothing to purge is a success" nothing_to_purge_is_a_success;
          case "nothing to purge does not prompt on a tty"
            nothing_to_purge_does_not_prompt_on_a_tty;
          case "a store that does not exist has nothing to purge"
            a_store_that_does_not_exist_has_nothing_to_purge;
          case "one failing item is reported and the rest are purged"
            one_failing_item_is_reported_and_the_rest_are_purged;
          case "quiet hides the summary but not failures"
            quiet_hides_the_summary_but_not_failures;
        ] );
    ]
