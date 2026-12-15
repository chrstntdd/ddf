open Lib
open Test_support

let check_s = Alcotest.(check string)

let strip () =
  check_s "trailing slashes" "a/b" (Paths.strip_trailing_slashes "a/b//");
  check_s "root stays" "/" (Paths.strip_trailing_slashes "/");
  check_s "untouched" "a" (Paths.strip_trailing_slashes "a")

let ok = function
  | Ok s -> s
  | Error e -> Alcotest.failf "unexpected error: %s" e

let resolve_relative_and_symlinked_parent () =
  with_tmp_dir @@ fun root ->
  mkdir_p (Filename.concat root "real/sub");
  Unix.symlink (Filename.concat root "real") (Filename.concat root "alias");
  let cwd = Filename.concat root "alias" in
  check_s "parent resolved through symlink"
    (Filename.concat root "real/sub")
    (ok (Paths.resolve_src ~cwd "sub/"));
  check_s "missing target is fine"
    (Filename.concat root "real/missing")
    (ok (Paths.resolve_src ~cwd "missing"));
  check_s ".. resolved physically, not through the alias"
    (Filename.concat root "real")
    (ok (Paths.resolve_src ~cwd:(Filename.concat root "alias/sub") ".."))

let resolve_keeps_final_symlink () =
  with_tmp_dir @@ fun root ->
  mkdir_p (Filename.concat root "target");
  Unix.symlink (Filename.concat root "target") (Filename.concat root "link");
  check_s "link/ is the link, not the target"
    (Filename.concat root "link")
    (ok (Paths.resolve_src ~cwd:root "link/"))

let resolve_missing_parent () =
  with_tmp_dir @@ fun root ->
  match Paths.resolve_src ~cwd:root "nope/child" with
  | Error _ -> ()
  | Ok p -> Alcotest.failf "expected an error, got %s" p

let resolve_lenient_keeps_missing_components () =
  with_tmp_dir @@ fun root ->
  mkdir_p (Filename.concat root "real");
  Unix.symlink (Filename.concat root "real") (Filename.concat root "alias");
  let cwd = Filename.concat root "alias" in
  check_s "existing ancestor resolved, missing parts kept"
    (Filename.concat root "real/gone/deeper/file")
    (Paths.resolve_lenient ~cwd "gone/deeper/file/");
  check_s "same as resolve_src when the parent exists"
    (ok (Paths.resolve_src ~cwd "file"))
    (Paths.resolve_lenient ~cwd "file")

let is_under () =
  let t = Alcotest.(check bool) in
  t "self" true (Paths.is_under ~root:"/a/b" "/a/b");
  t "child" true (Paths.is_under ~root:"/a/b" "/a/b/c");
  t "sibling prefix is not under" false (Paths.is_under ~root:"/a/b" "/a/bc");
  t "parent" false (Paths.is_under ~root:"/a/b" "/a");
  t "root contains all" true (Paths.is_under ~root:"/" "/x")

let display () =
  check_s "under cwd" "dist/app" (Paths.display ~cwd:"/w/api" "/w/api/dist/app");
  check_s "cwd itself" "." (Paths.display ~cwd:"/w/api" "/w/api");
  check_s "outside cwd" "/w/web/dist"
    (Paths.display ~cwd:"/w/api" "/w/web/dist");
  check_s "cwd is root" "tmp/x" (Paths.display ~cwd:"/" "/tmp/x")

let () =
  Alcotest.run "Paths"
    [
      ( "paths",
        [
          Alcotest.test_case "strip_trailing_slashes" `Quick strip;
          Alcotest.test_case "resolve through symlinked parent" `Quick
            resolve_relative_and_symlinked_parent;
          Alcotest.test_case "resolve keeps final symlink" `Quick
            resolve_keeps_final_symlink;
          Alcotest.test_case "resolve missing parent" `Quick
            resolve_missing_parent;
          Alcotest.test_case "resolve_lenient keeps missing components" `Quick
            resolve_lenient_keeps_missing_components;
          Alcotest.test_case "is_under" `Quick is_under;
          Alcotest.test_case "display" `Quick display;
        ] );
    ]
