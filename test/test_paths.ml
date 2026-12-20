open Ddf
open Test_support

let check_s = Alcotest.(check string)

let ok = function
  | Ok s -> Paths.to_string s
  | Error e -> Alcotest.failf "unexpected error: %s" (Unix.error_message e)

let resolve_relative_and_symlinked_parent () =
  with_tmp_dir @@ fun root ->
  mkdir_p (Filename.concat root "real/sub");
  Unix.symlink (Filename.concat root "real") (Filename.concat root "alias");
  let cwd = path (Filename.concat root "alias") in
  check_s "parent resolved through symlink"
    (Filename.concat root "real/sub")
    (ok (Paths.resolve_src ~cwd "sub/"));
  check_s "missing target is fine"
    (Filename.concat root "real/missing")
    (ok (Paths.resolve_src ~cwd "missing"));
  check_s ".. resolved physically, not through the alias"
    (Filename.concat root "real")
    (ok (Paths.resolve_src ~cwd:(path (Filename.concat root "alias/sub")) ".."))

let resolve_keeps_final_symlink () =
  with_tmp_dir @@ fun root ->
  mkdir_p (Filename.concat root "target");
  Unix.symlink (Filename.concat root "target") (Filename.concat root "link");
  check_s "link/ is the link, not the target"
    (Filename.concat root "link")
    (ok (Paths.resolve_src ~cwd:(path root) "link/"))

let resolve_missing_parent () =
  with_tmp_dir @@ fun root ->
  match Paths.resolve_src ~cwd:(path root) "nope/child" with
  | Error _ -> ()
  | Ok p -> Alcotest.failf "expected an error, got %s" (Paths.to_string p)

let resolve_lenient_keeps_missing_components () =
  with_tmp_dir @@ fun root ->
  mkdir_p (Filename.concat root "real");
  Unix.symlink (Filename.concat root "real") (Filename.concat root "alias");
  let cwd = path (Filename.concat root "alias") in
  let lenient arg = Paths.to_string (Paths.resolve_lenient ~cwd arg) in
  check_s "existing ancestor resolved, missing parts kept"
    (Filename.concat root "real/gone/deeper/file")
    (lenient "gone/deeper/file/");
  check_s "dot components in the missing part are applied"
    (Filename.concat root "real/kept")
    (lenient "gone/./deeper/../../kept/.");
  check_s "same as resolve_src when the parent exists"
    (ok (Paths.resolve_src ~cwd "file"))
    (lenient "file")

module G = QCheck2.Gen

let slashy = G.(string_size ~gen:(oneof_list [ '/'; 'a'; 'b' ]) (int_range 0 8))

let strip_removes_only_trailing_slashes =
  Test_support.qcheck "strip_trailing_slashes removes only trailing slashes"
    slashy ~print:(Printf.sprintf "%S") (fun s ->
      let r = Paths.strip_trailing_slashes s in
      let rest =
        String.sub s (String.length r) (String.length s - String.length r)
      in
      s = "" = (r = "")
      && String.starts_with ~prefix:r s
      && String.for_all (( = ) '/') rest
      && (r = "/" || r = "" || not (String.ends_with ~suffix:"/" r))
      && Paths.strip_trailing_slashes r = r)

let absolute =
  G.(
    map
      (fun segs -> "/" ^ String.concat "/" segs)
      (list_size (int_range 0 3) (oneof_list [ "a"; "b"; "ab" ])))

let segments p = List.filter (( <> ) "") (String.split_on_char '/' p)

let rec is_prefix xs ys =
  match (xs, ys) with
  | [], _ -> true
  | x :: xs, y :: ys -> x = y && is_prefix xs ys
  | _ :: _, [] -> false

let print_pair (a, b) = Printf.sprintf "%s %s" a b

let is_under_compares_whole_components =
  Test_support.qcheck "is_under means root's components prefix the path's"
    (G.pair absolute absolute) ~print:print_pair (fun (root, p) ->
      Paths.is_under ~root:(path root) (path p)
      = is_prefix (segments root) (segments p))

let display_is_relative_exactly_under_cwd =
  Test_support.qcheck "display is cwd-relative under cwd, absolute elsewhere"
    (G.pair absolute absolute) ~print:print_pair (fun (cwd, p) ->
      let d = Paths.display ~cwd:(path cwd) (path p) in
      if Paths.is_under ~root:(path cwd) (path p) then
        d = "." = (p = cwd)
        && (d = "." || (Filename.is_relative d && Filename.concat cwd d = p))
      else d = p)

let any_path =
  G.(
    map
      (fun segs -> String.concat "/" segs)
      (list_size (int_range 0 4) (oneof_list [ ""; "."; ".."; "a"; "b" ])))

let of_string_accepts_only_normalized_absolute_paths =
  Test_support.qcheck "of_string accepts exactly the normalized absolute paths"
    any_path ~print:(Printf.sprintf "%S") (fun s ->
      let normalized =
        s = "/"
        || String.starts_with ~prefix:"/" s
           && List.for_all
                (fun c -> not (List.mem c [ ""; "."; ".." ]))
                (List.tl (String.split_on_char '/' s))
      in
      Option.is_some (Paths.of_string s) = normalized)

(* Paths over names that sort between a directory and its children: '-' and
   '.' come before '/'. *)
let batch_path =
  G.(
    map
      (fun segs -> "/" ^ String.concat "/" segs)
      (list_size (int_range 0 4) (oneof_list [ "a"; "a-b"; "a.b"; "b" ])))

let drop_covered_matches_the_pairwise_check =
  Test_support.qcheck "drop_covered keeps what the pairwise check keeps"
    G.(list_size (int_range 0 12) batch_path)
    ~print:(String.concat " ")
    (fun ps ->
      let indexed = List.mapi (fun i p -> (i, p)) ps in
      let covered (i, p) =
        List.exists
          (fun (j, q) ->
            (j <> i && q <> p && Paths.is_under ~root:(path q) (path p))
            || (j < i && q = p))
          indexed
      in
      let expected_kept = List.filter (fun ip -> not (covered ip)) indexed in
      let kept, dropped = Paths.drop_covered (fun (_, p) -> path p) indexed in
      kept = expected_kept
      && List.length kept + List.length dropped = List.length ps
      && List.for_all
           (fun ((i, p), (j, q)) ->
             i <> j && Paths.is_under ~root:(path q) (path p))
           dropped)

let () =
  Test_support.run "Paths"
    [
      ( "paths",
        [
          strip_removes_only_trailing_slashes;
          Alcotest.test_case "resolve through symlinked parent" `Quick
            resolve_relative_and_symlinked_parent;
          Alcotest.test_case "resolve keeps final symlink" `Quick
            resolve_keeps_final_symlink;
          Alcotest.test_case "resolve missing parent" `Quick
            resolve_missing_parent;
          Alcotest.test_case "resolve_lenient keeps missing components" `Quick
            resolve_lenient_keeps_missing_components;
          is_under_compares_whole_components;
          display_is_relative_exactly_under_cwd;
          of_string_accepts_only_normalized_absolute_paths;
          drop_covered_matches_the_pairwise_check;
        ] );
    ]
