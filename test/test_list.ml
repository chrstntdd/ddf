open Lib
module T = Test_support

let now = 1_700_000_000.
let id s = Ids.of_string s |> Option.get
let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected: %s" e
let strings = Alcotest.(list string)

type fixture = { dir : string; work : string; root : string }

let with_fixture f =
  T.with_tmp_dir (fun dir ->
      let work = Filename.concat dir "work" in
      T.mkdir_p work;
      f { dir; work; root = Filename.concat dir "store" })

let store_of fx = Store.of_root Store.Env fx.root

let append fx kind ~op ~item ?src ?dest ?(ts = now) ?(argv = "ddf x") () =
  let store = store_of fx in
  T.mkdir_p store.root;
  ok
    (Events.with_db store.db (fun db ->
         ok
           (Events.append db
              {
                ts;
                op_id = id op;
                item_id = Some (id item);
                kind;
                src;
                dest;
                actor = "user";
                cwd = fx.work;
                argv;
                detail = None;
              })))

type node = File | Dir

let discard fx ~ts ~argv ~op ~item ~src node =
  let dest =
    Filename.concat
      (Filename.concat (store_of fx).graveyard item)
      (Filename.basename src)
  in
  (match node with File -> T.write_file dest "x" | Dir -> T.mkdir_p dest);
  append fx Discarded ~op ~item ~src ~dest ~ts ~argv ();
  dest

let events fx = ok (Events.with_db (store_of fx).db Events.all)

let count_kind fx kind =
  List.length
    (List.filter (fun (e : Events.t) -> e.event.kind = kind) (events fx))

let list ?(anywhere = false) ?(all = false) fx =
  let ctx, io =
    T.ctx
      ~env:[ ("DDF_HOME", fx.root) ]
      ~now ~argv:[ "ddf"; "list" ] ~cwd:fx.work ~home:fx.dir ()
  in
  let code = Cmd_list.run ctx ~anywhere ~all in
  (code, T.lines io.out, T.lines io.err)

let code_t =
  Alcotest.testable
    (fun fmt c -> Format.pp_print_int fmt (Ctx.Exit_code.to_int c))
    ( = )

let two_ops fx =
  let in_work name = Filename.concat fx.work name in
  ignore
    (discard fx ~ts:(now -. 7200.) ~argv:"ddf node_modules"
       ~op:"2e88000000000000" ~item:"41fa000000000000"
       ~src:(in_work "node_modules") Dir);
  ignore
    (discard fx ~ts:(now -. 240.) ~argv:"ddf dist build" ~op:"7f3a000000000000"
       ~item:"9c1e000000000000" ~src:(in_work "dist") Dir);
  ignore
    (discard fx ~ts:(now -. 240.) ~argv:"ddf dist build" ~op:"7f3a000000000000"
       ~item:"b20d000000000000" ~src:(in_work "build") Dir)

let test_scoped_output_matches_the_spec_format () =
  with_fixture (fun fx ->
      two_ops fx;
      let code, out, err = list fx in
      Alcotest.check code_t "exit" Ok code;
      Alcotest.check strings "stdout"
        [
          "op 7f3a · 4m ago · expires in 2d 23h · ddf dist build";
          "  9c1e  dist/";
          "  b20d  build/";
          "op 2e88 · 2h ago · expires in 2d 22h · ddf node_modules";
          "  41fa  node_modules/";
        ]
        out;
      Alcotest.check strings "stderr" [] err)

let test_files_have_no_trailing_slash () =
  with_fixture (fun fx ->
      ignore
        (discard fx ~ts:(now -. 30.) ~argv:"ddf a.txt" ~op:"1111000000000000"
           ~item:"2222000000000000"
           ~src:(Filename.concat fx.work "a.txt")
           File);
      let _, out, _ = list fx in
      Alcotest.check strings "stdout"
        [
          "op 1111 · just now · expires in 2d 23h · ddf a.txt"; "  2222  a.txt";
        ]
        out)

let test_scope_hides_items_outside_cwd_and_anywhere_shows_them () =
  with_fixture (fun fx ->
      two_ops fx;
      let outside = Filename.concat fx.dir "elsewhere/data" in
      ignore
        (discard fx ~ts:(now -. 60.) ~argv:"ddf data" ~op:"3333000000000000"
           ~item:"4444000000000000" ~src:outside Dir);
      let _, scoped, _ = list fx in
      Alcotest.(check bool)
        "outside hidden" false
        (List.exists (fun l -> String.ends_with ~suffix:"data/" l) scoped);
      let _, wide, _ = list ~anywhere:true fx in
      Alcotest.check strings "outside shown first, with absolute path"
        [
          "op 3333 · 1m ago · expires in 2d 23h · ddf data";
          "  4444  " ^ outside ^ "/";
        ]
        (List.filteri (fun i _ -> i < 2) wide);
      Alcotest.(check int) "all lines" 7 (List.length wide))

let test_all_shows_restored_and_expired_items_with_status () =
  with_fixture (fun fx ->
      let in_work name = Filename.concat fx.work name in
      ignore
        (discard fx ~ts:(now -. 300.) ~argv:"ddf a b c" ~op:"5555000000000000"
           ~item:"a1a1000000000000" ~src:(in_work "live.txt") File);
      let restored =
        discard fx ~ts:(now -. 300.) ~argv:"ddf a b c" ~op:"5555000000000000"
          ~item:"b2b2000000000000" ~src:(in_work "back.txt") File
      in
      append fx Restored ~op:"6666000000000000" ~item:"b2b2000000000000"
        ~src:(in_work "back.txt") ~dest:restored ();
      let gone =
        discard fx ~ts:(now -. 300.) ~argv:"ddf a b c" ~op:"5555000000000000"
          ~item:"c3c3000000000000" ~src:(in_work "gone.txt") File
      in
      Unix.unlink gone;
      let code, out, _ = list ~all:true fx in
      Alcotest.check code_t "exit" Ok code;
      Alcotest.check strings "stdout"
        [
          "op 5555 · 5m ago · expires in 2d 23h · ddf a b c";
          "  a1a1  live.txt  restorable";
          "  b2b2  back.txt  restored";
          "  c3c3  gone.txt  expired";
        ]
        out)

let test_default_view_hides_non_restorable_items () =
  with_fixture (fun fx ->
      let in_work name = Filename.concat fx.work name in
      ignore
        (discard fx ~ts:(now -. 300.) ~argv:"ddf a b" ~op:"5555000000000000"
           ~item:"a1a1000000000000" ~src:(in_work "live.txt") File);
      let restored =
        discard fx ~ts:(now -. 300.) ~argv:"ddf a b" ~op:"5555000000000000"
          ~item:"b2b2000000000000" ~src:(in_work "back.txt") File
      in
      append fx Restored ~op:"6666000000000000" ~item:"b2b2000000000000"
        ~src:(in_work "back.txt") ~dest:restored ();
      let _, out, _ = list fx in
      Alcotest.check strings "stdout"
        [ "op 5555 · 5m ago · expires in 2d 23h · ddf a b"; "  a1a1  live.txt" ]
        out)

let test_expired_item_disappears_and_is_logged_once () =
  with_fixture (fun fx ->
      let dest =
        discard fx ~ts:(now -. 300.) ~argv:"ddf gone.txt" ~op:"7777000000000000"
          ~item:"d4d4000000000000"
          ~src:(Filename.concat fx.work "gone.txt")
          File
      in
      Unix.unlink dest;
      let code, out, err = list fx in
      Alcotest.check code_t "exit" Ok code;
      Alcotest.check strings "stdout" [] out;
      Alcotest.check strings "stderr"
        [ "nothing to restore under " ^ fx.work ]
        err;
      Alcotest.(check int)
        "observed_expired logged" 1
        (count_kind fx Observed_expired);
      ignore (list fx);
      Alcotest.(check int) "logged once" 1 (count_kind fx Observed_expired))

let test_nothing_to_list_notes_on_stderr_and_exits_0 () =
  with_fixture (fun fx ->
      let code, out, err = list fx in
      Alcotest.check code_t "exit" Ok code;
      Alcotest.check strings "stdout" [] out;
      Alcotest.check strings "stderr"
        [ "nothing to restore under " ^ fx.work ]
        err;
      let _, _, wide = list ~anywhere:true fx in
      Alcotest.check strings "anywhere note" [ "nothing to restore" ] wide)

let test_merges_the_local_and_global_stores_newest_first () =
  T.with_tmp_dir (fun dir ->
      let work = Filename.concat dir "work" in
      let local = Store.of_root Local (Filename.concat work ".ddf") in
      let global = Store.of_root Global (Filename.concat dir "xdg/ddf") in
      let put (store : Store.t) ~ts ~op ~item ~name =
        let dest = Filename.concat store.graveyard (item ^ "/" ^ name) in
        T.write_file dest "x";
        ok
          (Events.with_db store.db (fun db ->
               ok
                 (Events.append db
                    {
                      ts;
                      op_id = id op;
                      item_id = Some (id item);
                      kind = Discarded;
                      src = Some (Filename.concat work name);
                      dest = Some dest;
                      actor = "user";
                      cwd = work;
                      argv = "ddf " ^ name;
                      detail = None;
                    })))
      in
      T.mkdir_p local.root;
      put local ~ts:(now -. 600.) ~op:"8888000000000000"
        ~item:"e5e5000000000000" ~name:"local.txt";
      put global ~ts:(now -. 60.) ~op:"9999000000000000"
        ~item:"f6f6000000000000" ~name:"global.txt";
      let ctx, io =
        T.ctx
          ~env:[ ("XDG_DATA_HOME", Filename.concat dir "xdg") ]
          ~now ~cwd:work ~home:dir ()
      in
      let code = Cmd_list.run ctx ~anywhere:false ~all:false in
      Alcotest.check code_t "exit" Ok code;
      Alcotest.check strings "stdout"
        [
          "op 9999 · 1m ago · expires in 2d 23h · ddf global.txt";
          "  f6f6  global.txt";
          "op 8888 · 10m ago · expires in 2d 23h · ddf local.txt";
          "  e5e5  local.txt";
        ]
        (T.lines io.out))

let () =
  Alcotest.run "List"
    [
      ( "list",
        [
          Alcotest.test_case "scoped output matches the spec format" `Quick
            test_scoped_output_matches_the_spec_format;
          Alcotest.test_case "files have no trailing slash" `Quick
            test_files_have_no_trailing_slash;
          Alcotest.test_case "scope hides outside items and anywhere shows them"
            `Quick test_scope_hides_items_outside_cwd_and_anywhere_shows_them;
          Alcotest.test_case "all shows restored and expired items" `Quick
            test_all_shows_restored_and_expired_items_with_status;
          Alcotest.test_case "default view hides non restorable items" `Quick
            test_default_view_hides_non_restorable_items;
          Alcotest.test_case "an expired item disappears and is logged once"
            `Quick test_expired_item_disappears_and_is_logged_once;
          Alcotest.test_case "nothing to list notes on stderr and exits 0"
            `Quick test_nothing_to_list_notes_on_stderr_and_exits_0;
          Alcotest.test_case "merges local and global stores newest first"
            `Quick test_merges_the_local_and_global_stores_newest_first;
        ] );
    ]
