open Ddf

let is_confirm () =
  List.iter
    (fun (line, want) ->
      Alcotest.(check bool)
        (Printf.sprintf "%S" line) want
        (Prompt.is_confirm_line line))
    [
      ("y", true);
      ("Y", true);
      (" yes \n", true);
      ("", false);
      ("n", false);
      (String.make 100 'y', false);
    ]

let confirm_needs_tty () =
  let ctx, io =
    Test_support.ctx ~stdin_tty:false ~input:[ "y" ] ~cwd:"/" ~home:"/" ()
  in
  Alcotest.(check bool) "no tty means no" false (Prompt.confirm ctx "go?");
  Alcotest.(check (list string)) "nothing asked" [] (Test_support.lines io.err)

let confirm_reads_answer () =
  let ctx, io =
    Test_support.ctx ~stdin_tty:true ~input:[ "y" ] ~cwd:"/" ~home:"/" ()
  in
  Alcotest.(check bool) "yes" true (Prompt.confirm ctx "go?");
  Alcotest.(check (list string))
    "question on stderr" [ "go? [y/N]" ]
    (Test_support.lines io.err);
  Alcotest.(check bool) "end of input is no" false (Prompt.confirm ctx "again?")

let () =
  Test_support.run "Prompt"
    [
      ( "prompt",
        [
          Alcotest.test_case "is_confirm_line" `Quick is_confirm;
          Alcotest.test_case "confirm needs a tty" `Quick confirm_needs_tty;
          Alcotest.test_case "confirm reads one line" `Quick
            confirm_reads_answer;
        ] );
    ]
