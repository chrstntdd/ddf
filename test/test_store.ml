open Ddf
module T = Test_support

let store_t =
  let kind_name = function Store.Env -> "Env" | Global -> "Global" in
  Alcotest.testable
    (fun ppf (s : Store.t) ->
      Format.fprintf ppf "%s %s" (kind_name s.kind) (Ddf.Paths.to_string s.root))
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
  let s = Store.of_root Env "/a/store" in
  Alcotest.(check string) "db" "/a/store/ddf.db" s.db;
  Alcotest.(check string)
    "graveyard" "/a/store/graveyard"
    (Ddf.Paths.to_string s.graveyard)

let test_resolve_prefers_ddf_home_over_global () =
  with_world (fun ~tmp ~home ~work ->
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

let test_resolve_makes_a_relative_ddf_home_absolute () =
  with_world (fun ~tmp:_ ~home ~work ->
      let ctx = ctx_of ~env:[ ("DDF_HOME", "store") ] ~cwd:work ~home () in
      Alcotest.check store_t "under cwd"
        (Store.of_root Env (Filename.concat work "store"))
        (Store.resolve ctx))

let test_resolve_falls_back_to_global () =
  with_world (fun ~tmp ~home ~work ->
      let env = [ ("XDG_DATA_HOME", Filename.concat tmp "xdg") ] in
      let ctx = ctx_of ~env ~cwd:work ~home () in
      Alcotest.check store_t "global store"
        (Store.of_root Global (Filename.concat tmp "xdg/ddf"))
        (Store.resolve ctx))

let test_resolve_treats_empty_ddf_home_as_unset () =
  with_world (fun ~tmp ~home ~work ->
      let env =
        [ ("DDF_HOME", ""); ("XDG_DATA_HOME", Filename.concat tmp "xdg") ]
      in
      let ctx = ctx_of ~env ~cwd:work ~home () in
      Alcotest.check store_t "global store"
        (Store.of_root Global (Filename.concat tmp "xdg/ddf"))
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
        (Sys.is_directory (Ddf.Paths.to_string store.graveyard));
      Alcotest.(check bool) "db not created" false (T.exists store.db))

let test_ensure_is_idempotent () =
  with_world (fun ~tmp ~home:_ ~work:_ ->
      let store = Store.of_root Env (Filename.concat tmp "store") in
      expect_ok (Store.ensure store);
      let kept =
        Filename.concat (Ddf.Paths.to_string store.graveyard) "abc/file"
      in
      T.write_file kept "data";
      expect_ok (Store.ensure store);
      Alcotest.(check string) "item kept" "data" (T.read_file kept))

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
    Alcotest.(check (option string))
      name expected
      (Option.map Paths.to_string (Store.label store))
  in
  check "global" None (Store.of_root Global "/g/ddf");
  check "env" (Some "/e") (Store.of_root Env "/e")

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Test_support.run "Store"
    [
      ( "of_root",
        [
          case "derives db and graveyard paths"
            test_of_root_derives_db_and_graveyard;
        ] );
      ( "resolve",
        [
          case "prefers DDF_HOME over the global store"
            test_resolve_prefers_ddf_home_over_global;
          case "makes a relative DDF_HOME absolute"
            test_resolve_makes_a_relative_ddf_home_absolute;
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
      ( "ensure",
        [
          case "creates root and graveyard"
            test_ensure_creates_root_and_graveyard;
          case "is idempotent" test_ensure_is_idempotent;
          case "reports an unwritable root with the DDF_HOME hint"
            test_ensure_reports_an_unwritable_root_with_the_ddf_home_hint;
          case "reports a root that is a file"
            test_ensure_reports_a_root_that_is_a_file;
        ] );
      ("label", [ case "is None for global and the root otherwise" test_label ]);
    ]
