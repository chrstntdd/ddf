open Lib

let strings = Alcotest.(list string)

let puts_the_title_then_each_block_after_a_blank_line () =
  Alcotest.check strings "lines"
    [
      "-- PATH NOT FOUND";
      "";
      "I cannot find 'nope'.";
      "";
      "    ddf -y nope";
      "";
    ]
    (Report.render
       (Report.make "PATH NOT FOUND"
          [ Text "I cannot find 'nope'."; Indented [ "ddf -y nope" ] ]))

let wraps_text_at_80_columns_and_never_wraps_snippets () =
  let long = String.make 100 'x' in
  Alcotest.check strings "body"
    [
      "-- T";
      "";
      "A purge deletes items for good, so I ask first. I cannot ask here \
       because stdin";
      "is not a terminal.";
      "";
      "    " ^ long;
      "";
    ]
    (Report.render
       (Report.make "T"
          [
            Text
              "A purge deletes items for good, so I ask first. I cannot ask \
               here because stdin is not a terminal.";
            Indented [ long ];
          ]))

let quotes_a_shell_word_only_when_needed () =
  Alcotest.(check string)
    "bare" "../home/Documents"
    (Report.shell_word "../home/Documents");
  Alcotest.(check string) "space" "'my dir'" (Report.shell_word "my dir");
  Alcotest.(check string) "empty" "''" (Report.shell_word "")

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "Report"
    [
      ( "render",
        [
          case "puts the title, then each block after a blank line"
            puts_the_title_then_each_block_after_a_blank_line;
          case "wraps text at 80 columns and never wraps snippets"
            wraps_text_at_80_columns_and_never_wraps_snippets;
        ] );
      ( "shell_word",
        [ case "quotes only when needed" quotes_a_shell_word_only_when_needed ]
      );
    ]
