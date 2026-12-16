open Lib
module T = Test_support

let store_t =
  let kind_name = function
    | Store.Env -> "Env"
    | Local -> "Local"
    | Global -> "Global"
  in
  Alcotest.testable
    (fun ppf (s : Store.t) ->
      Format.fprintf ppf "%s %s" (kind_name s.kind) s.root)
    ( = )

let uname_is_darwin () =
  let ic = Unix.open_process_args_in "uname" [| "uname"; "-s" |] in
  let name = String.trim (In_channel.input_all ic) in
  ignore (Unix.close_process_in ic);
  name = "Darwin"

let with_world f =
  T.with_tmp_dir (fun tmp ->
      let home = Filename.concat tmp "home" in
      let work = Filename.concat tmp "work" in
      T.mkdir_p home;
      T.mkdir_p work;
      f ~tmp ~home ~work)

let ctx_of ?env ~cwd ~home () = fst (T.ctx ?env ~cwd ~home ())

let default_global ~home =
  if uname_is_darwin () then
    Filename.concat home "Library/Application Support/ddf"
  else Filename.concat home ".local/share/ddf"

let test_of_root_derives_db_and_graveyard () =
  let s = Store.of_root Local "/a/.ddf" in
  Alcotest.(check string) "db" "/a/.ddf/ddf.db" s.db;
  Alcotest.(check string) "graveyard" "/a/.ddf/graveyard" s.graveyard

let test_resolve_prefers_ddf_home_over_local_and_global () =
  with_world (fun ~tmp ~home ~work ->
      T.mkdir_p (Filename.concat work ".ddf");
      let env =
        [
          ("DDF_HOME", Filename.concat tmp "env-store");
          ("XDG_DATA_HOME", Filename.concat tmp "xdg");
        ]
      in
      let ctx = ctx_of ~env ~cwd:work ~home () in
      Alcotest.check store_t "env store wins"
        (Store.of_root Env (Filename.concat tmp "env-store"))
        (Store.resolve ctx))

let test_resolve_prefers_local_over_global () =
  with_world (fun ~tmp ~home ~work ->
      let local = Filename.concat work ".ddf" in
      T.mkdir_p local;
      let env = [ ("XDG_DATA_HOME", Filename.concat tmp "xdg") ] in
      let ctx = ctx_of ~env ~cwd:work ~home () in
      Alcotest.check store_t "local store wins"
        (Store.of_root Local local)
        (Store.resolve ctx))

let test_resolve_falls_back_to_global () =
  with_world (fun ~tmp ~home ~work ->
      let env = [ ("XDG_DATA_HOME", Filename.concat tmp "xdg") ] in
      let ctx = ctx_of ~env ~cwd:work ~home () in
      Alcotest.check store_t "global store"
        (Store.of_root Global (Filename.concat tmp "xdg/ddf"))
        (Store.resolve ctx))

let test_resolve_treats_empty_ddf_home_as_unset () =
  with_world (fun ~tmp:_ ~home ~work ->
      let local = Filename.concat work ".ddf" in
      T.mkdir_p local;
      let ctx = ctx_of ~env:[ ("DDF_HOME", "") ] ~cwd:work ~home () in
      Alcotest.check store_t "local store"
        (Store.of_root Local local)
        (Store.resolve ctx))

let test_resolve_touches_nothing_on_disk () =
  with_world (fun ~tmp ~home ~work ->
      let xdg = Filename.concat tmp "xdg" in
      let ctx = ctx_of ~env:[ ("XDG_DATA_HOME", xdg) ] ~cwd:work ~home () in
      ignore (Store.resolve ctx);
      Alcotest.(check bool) "xdg not created" false (T.exists xdg))

let test_global_root_uses_xdg_data_home () =
  with_world (fun ~tmp ~home ~work ->
      let xdg = Filename.concat tmp "xdg" in
      let ctx = ctx_of ~env:[ ("XDG_DATA_HOME", xdg) ] ~cwd:work ~home () in
      Alcotest.(check string) "root" (xdg ^ "/ddf") (Store.global_root ctx))

let test_global_root_ignores_empty_xdg_data_home () =
  with_world (fun ~tmp:_ ~home ~work ->
      let ctx = ctx_of ~env:[ ("XDG_DATA_HOME", "") ] ~cwd:work ~home () in
      Alcotest.(check string)
        "root" (default_global ~home) (Store.global_root ctx))

let test_global_root_uses_platform_default_without_xdg () =
  with_world (fun ~tmp:_ ~home ~work ->
      let ctx = ctx_of ~cwd:work ~home () in
      Alcotest.(check string)
        "root" (default_global ~home) (Store.global_root ctx))

let test_find_local_finds_ddf_two_levels_up () =
  with_world (fun ~tmp:_ ~home:_ ~work ->
      let local = Filename.concat work ".ddf" in
      T.mkdir_p local;
      let deep = Filename.concat work "a/b" in
      T.mkdir_p deep;
      let ctx = ctx_of ~cwd:deep ~home:work () in
      Alcotest.(check (option store_t))
        "found"
        (Some (Store.of_root Local local))
        (Store.find_local ctx))

let test_find_local_prefers_the_nearest_ddf () =
  with_world (fun ~tmp:_ ~home:_ ~work ->
      let outer = Filename.concat work ".ddf" in
      let inner = Filename.concat work "a/.ddf" in
      T.mkdir_p outer;
      T.mkdir_p inner;
      let cwd = Filename.concat work "a/b" in
      T.mkdir_p cwd;
      let ctx = ctx_of ~cwd ~home:work () in
      Alcotest.(check (option store_t))
        "inner"
        (Some (Store.of_root Local inner))
        (Store.find_local ctx))

let test_find_local_finds_ddf_in_cwd () =
  with_world (fun ~tmp:_ ~home:_ ~work ->
      let local = Filename.concat work ".ddf" in
      T.mkdir_p local;
      let ctx = ctx_of ~cwd:work ~home:work () in
      Alcotest.(check (option store_t))
        "found"
        (Some (Store.of_root Local local))
        (Store.find_local ctx))

let test_find_local_skips_a_regular_file_named_ddf () =
  with_world (fun ~tmp:_ ~home:_ ~work ->
      let real = Filename.concat work ".ddf" in
      T.mkdir_p real;
      let cwd = Filename.concat work "sub" in
      T.write_file (Filename.concat cwd ".ddf") "not a store";
      let ctx = ctx_of ~cwd ~home:work () in
      Alcotest.(check (option store_t))
        "parent store"
        (Some (Store.of_root Local real))
        (Store.find_local ctx))

let test_find_local_returns_none_when_no_ddf_exists () =
  with_world (fun ~tmp:_ ~home:_ ~work ->
      let ctx = ctx_of ~cwd:work ~home:work () in
      Alcotest.(check (option store_t)) "empty tree" None (Store.find_local ctx);
      T.write_file (Filename.concat work ".ddf") "just a file";
      Alcotest.(check (option store_t))
        "only a file" None (Store.find_local ctx))

let test_readable_returns_only_ddf_home_when_set () =
  with_world (fun ~tmp ~home ~work ->
      T.mkdir_p (Filename.concat work ".ddf");
      let env = [ ("DDF_HOME", Filename.concat tmp "env-store") ] in
      let ctx = ctx_of ~env ~cwd:work ~home () in
      Alcotest.(check (list store_t))
        "only env"
        [ Store.of_root Env (Filename.concat tmp "env-store") ]
        (Store.readable ctx))

let test_readable_lists_local_then_global () =
  with_world (fun ~tmp ~home ~work ->
      let local = Filename.concat work ".ddf" in
      T.mkdir_p local;
      let env = [ ("XDG_DATA_HOME", Filename.concat tmp "xdg") ] in
      let ctx = ctx_of ~env ~cwd:work ~home () in
      Alcotest.(check (list store_t))
        "local then global"
        [
          Store.of_root Local local;
          Store.of_root Global (Filename.concat tmp "xdg/ddf");
        ]
        (Store.readable ctx))

let test_readable_lists_only_global_without_a_local_store () =
  with_world (fun ~tmp ~home ~work ->
      let env = [ ("XDG_DATA_HOME", Filename.concat tmp "xdg") ] in
      let ctx = ctx_of ~env ~cwd:work ~home () in
      Alcotest.(check (list store_t))
        "global only"
        [ Store.of_root Global (Filename.concat tmp "xdg/ddf") ]
        (Store.readable ctx))

let test_readable_lists_a_directory_reached_twice_once () =
  with_world (fun ~tmp ~home ~work ->
      let local = Filename.concat work ".ddf" in
      T.mkdir_p local;
      let xdg = Filename.concat tmp "xdg" in
      T.mkdir_p xdg;
      Unix.symlink local (Filename.concat xdg "ddf");
      let ctx = ctx_of ~env:[ ("XDG_DATA_HOME", xdg) ] ~cwd:work ~home () in
      Alcotest.(check (list store_t))
        "local only"
        [ Store.of_root Local local ]
        (Store.readable ctx))

let expect_ok = function
  | Ok () -> ()
  | Error r -> Alcotest.fail (String.concat "\n" (Report.render r))

let test_ensure_creates_root_and_graveyard () =
  with_world (fun ~tmp ~home:_ ~work:_ ->
      let root = Filename.concat tmp "deep/er/store" in
      let store = Store.of_root Global root in
      expect_ok (Store.ensure store);
      Alcotest.(check bool)
        "graveyard dir" true
        (Sys.is_directory store.graveyard);
      Alcotest.(check bool)
        "no gitignore" false
        (T.exists (Filename.concat root ".gitignore")))

let test_ensure_writes_gitignore_only_for_local () =
  with_world (fun ~tmp ~home:_ ~work:_ ->
      let local = Store.of_root Local (Filename.concat tmp "l/.ddf") in
      let env = Store.of_root Env (Filename.concat tmp "e") in
      expect_ok (Store.ensure local);
      expect_ok (Store.ensure env);
      Alcotest.(check string)
        "local gitignore" "*\n"
        (T.read_file (Filename.concat local.root ".gitignore"));
      Alcotest.(check bool)
        "env has none" false
        (T.exists (Filename.concat env.root ".gitignore")))

let test_ensure_is_idempotent () =
  with_world (fun ~tmp ~home:_ ~work:_ ->
      let store = Store.of_root Local (Filename.concat tmp ".ddf") in
      expect_ok (Store.ensure store);
      let kept = Filename.concat store.graveyard "abc/file" in
      T.write_file kept "data";
      expect_ok (Store.ensure store);
      Alcotest.(check string) "item kept" "data" (T.read_file kept);
      Alcotest.(check string)
        "gitignore" "*\n"
        (T.read_file (Filename.concat store.root ".gitignore")))

let test_ensure_keeps_an_existing_gitignore () =
  with_world (fun ~tmp ~home:_ ~work:_ ->
      let store = Store.of_root Local (Filename.concat tmp ".ddf") in
      let gitignore = Filename.concat store.root ".gitignore" in
      T.write_file gitignore "custom\n";
      expect_ok (Store.ensure store);
      Alcotest.(check string) "untouched" "custom\n" (T.read_file gitignore))

let test_ensure_does_not_write_through_a_gitignore_symlink () =
  with_world (fun ~tmp ~home:_ ~work:_ ->
      let store = Store.of_root Local (Filename.concat tmp ".ddf") in
      T.mkdir_p store.root;
      let target = Filename.concat tmp "elsewhere" in
      T.write_file target "precious\n";
      Unix.symlink target (Filename.concat store.root ".gitignore");
      expect_ok (Store.ensure store);
      Alcotest.(check string) "target" "precious\n" (T.read_file target))

let test_ensure_reports_an_unwritable_root_with_the_ddf_home_hint () =
  if Unix.getuid () = 0 then (
    prerr_endline
      "skipped: running as root, chmod 0o500 does not stop root from writing";
    Alcotest.skip ())
  else
    with_world (fun ~tmp ~home:_ ~work:_ ->
        let root = Filename.concat tmp "locked" in
        T.mkdir_p root;
        Unix.chmod root 0o500;
        Fun.protect
          ~finally:(fun () -> Unix.chmod root 0o755)
          (fun () ->
            match Store.ensure (Store.of_root Global root) with
            | Ok () -> Alcotest.fail "expected an error"
            | Error report ->
                let lines = Report.render report in
                Alcotest.(check string)
                  "title" "-- GRAVEYARD NOT WRITABLE" (List.hd lines);
                Alcotest.(check bool)
                  "names the root" true
                  (T.contains
                     ~sub:("I cannot write to the graveyard at " ^ root ^ ":")
                     (T.prose lines));
                Alcotest.(check bool)
                  "quotes the OS error" true
                  (List.mem "    Permission denied" lines);
                Alcotest.(check bool)
                  "suggests DDF_HOME" true
                  (List.mem "    export DDF_HOME=$PWD/.ddf" lines)))

let test_ensure_reports_a_root_that_is_a_file () =
  with_world (fun ~tmp ~home:_ ~work:_ ->
      let root = Filename.concat tmp "afile" in
      T.write_file root "x";
      match Store.ensure (Store.of_root Env root) with
      | Ok () -> Alcotest.fail "expected an error"
      | Error report ->
          Alcotest.(check bool)
            "names the root" true
            (T.contains
               ~sub:("I cannot write to the graveyard at " ^ root ^ ":")
               (T.prose (Report.render report))))

let test_label () =
  let check name expected store =
    Alcotest.(check (option string)) name expected (Store.label store)
  in
  check "global" None (Store.of_root Global "/g/ddf");
  check "local" (Some "/p/.ddf") (Store.of_root Local "/p/.ddf");
  check "env" (Some "/e") (Store.of_root Env "/e")

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "Store"
    [
      ( "of_root",
        [
          case "derives db and graveyard paths"
            test_of_root_derives_db_and_graveyard;
        ] );
      ( "resolve",
        [
          case "prefers DDF_HOME over local and global"
            test_resolve_prefers_ddf_home_over_local_and_global;
          case "prefers a local store over global"
            test_resolve_prefers_local_over_global;
          case "falls back to the global store"
            test_resolve_falls_back_to_global;
          case "treats an empty DDF_HOME as unset"
            test_resolve_treats_empty_ddf_home_as_unset;
          case "touches nothing on disk" test_resolve_touches_nothing_on_disk;
        ] );
      ( "global_root",
        [
          case "uses XDG_DATA_HOME when set" test_global_root_uses_xdg_data_home;
          case "ignores an empty XDG_DATA_HOME"
            test_global_root_ignores_empty_xdg_data_home;
          case "uses the platform default without XDG_DATA_HOME"
            test_global_root_uses_platform_default_without_xdg;
        ] );
      ( "find_local",
        [
          case "finds .ddf two levels up"
            test_find_local_finds_ddf_two_levels_up;
          case "finds .ddf in the cwd itself" test_find_local_finds_ddf_in_cwd;
          case "prefers the nearest .ddf"
            test_find_local_prefers_the_nearest_ddf;
          case "skips a regular file named .ddf"
            test_find_local_skips_a_regular_file_named_ddf;
          case "returns None when no .ddf exists"
            test_find_local_returns_none_when_no_ddf_exists;
        ] );
      ( "readable",
        [
          case "returns only DDF_HOME when set"
            test_readable_returns_only_ddf_home_when_set;
          case "lists local then global" test_readable_lists_local_then_global;
          case "lists only global without a local store"
            test_readable_lists_only_global_without_a_local_store;
          case "lists a directory reached twice once"
            test_readable_lists_a_directory_reached_twice_once;
        ] );
      ( "ensure",
        [
          case "creates root and graveyard"
            test_ensure_creates_root_and_graveyard;
          case "writes .gitignore only for a local store"
            test_ensure_writes_gitignore_only_for_local;
          case "is idempotent" test_ensure_is_idempotent;
          case "keeps an existing .gitignore"
            test_ensure_keeps_an_existing_gitignore;
          case "does not write through a .gitignore symlink"
            test_ensure_does_not_write_through_a_gitignore_symlink;
          case "reports an unwritable root with the DDF_HOME hint"
            test_ensure_reports_an_unwritable_root_with_the_ddf_home_hint;
          case "reports a root that is a file"
            test_ensure_reports_a_root_that_is_a_file;
        ] );
      ("label", [ case "is None for global and the root otherwise" test_label ]);
    ]
