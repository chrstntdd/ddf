open Ddf
module T = Test_support

let ( // ) = Filename.concat

let expect_eexist ~src ~dst =
  match Fs.rename_noreplace src dst with
  | () -> Alcotest.fail "renamed over an existing path"
  | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ()

let test_moves_to_a_free_path () =
  T.with_tmp_dir (fun d ->
      T.write_file (d // "a") "x";
      Fs.rename_noreplace (d // "a") (d // "b");
      Alcotest.(check bool) "src gone" false (T.exists (d // "a"));
      Alcotest.(check string) "dst" "x" (T.read_file (d // "b")))

let test_refuses_an_existing_file () =
  T.with_tmp_dir (fun d ->
      T.write_file (d // "a") "new";
      T.write_file (d // "b") "old";
      expect_eexist ~src:(d // "a") ~dst:(d // "b");
      Alcotest.(check string) "dst kept" "old" (T.read_file (d // "b"));
      Alcotest.(check string) "src kept" "new" (T.read_file (d // "a")))

let test_refuses_an_empty_directory () =
  T.with_tmp_dir (fun d ->
      T.mkdir_p (d // "a");
      T.write_file (d // "a" // "f") "x";
      T.mkdir_p (d // "b");
      expect_eexist ~src:(d // "a") ~dst:(d // "b");
      Alcotest.(check bool) "dst still empty" false (T.exists (d // "b" // "f"));
      Alcotest.(check bool) "src kept" true (T.exists (d // "a" // "f")))

let test_refuses_a_path_with_a_nul_byte () =
  T.with_tmp_dir (fun d ->
      T.write_file (d // "a") "x";
      (match Fs.rename_noreplace (d // "a\000ignored") (d // "b") with
      | () -> Alcotest.fail "renamed a path cut short at its NUL byte"
      | exception Unix.Unix_error _ -> ());
      (match Fs.rename_noreplace (d // "a") (d // "b\000ignored") with
      | () -> Alcotest.fail "renamed to a path cut short at its NUL byte"
      | exception Unix.Unix_error _ -> ());
      Alcotest.(check bool) "src kept" true (T.exists (d // "a"));
      Alcotest.(check bool)
        "nothing at the cut-short dst" false
        (T.exists (d // "b")))

let () =
  Test_support.run "Fs"
    [
      ( "rename_noreplace",
        [
          Alcotest.test_case "moves to a free path" `Quick
            test_moves_to_a_free_path;
          Alcotest.test_case "refuses an existing file" `Quick
            test_refuses_an_existing_file;
          Alcotest.test_case "refuses an empty directory" `Quick
            test_refuses_an_empty_directory;
          Alcotest.test_case "refuses a path with a NUL byte" `Quick
            test_refuses_a_path_with_a_nul_byte;
        ] );
    ]
