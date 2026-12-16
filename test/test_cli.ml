open Ddf

let quote s = Printf.sprintf "%S" s
let quoted_list xs = "[" ^ String.concat "; " (List.map quote xs) ^ "]"

let show = function
  | Ok (Command.Discard { force; paths }) ->
      Printf.sprintf "Discard { force = %b; paths = %s }" force
        (quoted_list paths)
  | Ok (Command.Undo { targets }) ->
      Printf.sprintf "Undo { targets = %s }" (quoted_list targets)
  | Ok (Command.List { anywhere }) ->
      Printf.sprintf "List { anywhere = %b }" anywhere
  | Ok (Command.Purge { yes; anywhere; targets }) ->
      Printf.sprintf "Purge { yes = %b; anywhere = %b; targets = %s }" yes
        anywhere (quoted_list targets)
  | Error code -> Printf.sprintf "Error %d" (Ctx.Exit_code.to_int code)

let result_t =
  Alcotest.testable (fun ppf r -> Format.pp_print_string ppf (show r)) ( = )

let discards ?(force = false) paths = Ok (Command.Discard { force; paths })
let undoes targets = Ok (Command.Undo { targets })
let lists ?(anywhere = false) () = Ok (Command.List { anywhere })

let purges ?(yes = false) ?(anywhere = false) targets =
  Ok (Command.Purge { yes; anywhere; targets })

let usage_error = Error `Usage
let exits_cleanly = Error `Ok

let discard_cases =
  [
    ("a plain path is discarded", [ "notes.txt" ], discards [ "notes.txt" ]);
    ( "several paths are all discarded",
      [ "a"; "b"; "c" ],
      discards [ "a"; "b"; "c" ] );
    ("-f sets force", [ "-f"; "a" ], discards ~force:true [ "a" ]);
    ("--force sets force", [ "--force"; "a" ], discards ~force:true [ "a" ]);
    ("a flag may follow the path", [ "a"; "-f" ], discards ~force:true [ "a" ]);
    ("pur is a path, not purge", [ "pur" ], discards [ "pur" ]);
    ("und is a path, not undo", [ "und" ], discards [ "und" ]);
    ("lis is a path, not list", [ "lis" ], discards [ "lis" ]);
    ( "an abbreviation keeps its other arguments as paths",
      [ "pur"; "x" ],
      discards [ "pur"; "x" ] );
    ( "a name longer than a subcommand is a path",
      [ "undos" ],
      discards [ "undos" ] );
    ( "a subcommand name in another case is a path",
      [ "UNDO" ],
      discards [ "UNDO" ] );
    ( "a subcommand name with a slash is a path",
      [ "undo/" ],
      discards [ "undo/" ] );
    ("-- makes undo a path", [ "--"; "undo" ], discards [ "undo" ]);
    ("-- makes a flag-like name a path", [ "--"; "-i" ], discards [ "-i" ]);
    ("./undo is a path", [ "./undo" ], discards [ "./undo" ]);
    ("node_modules is a path", [ "node_modules" ], discards [ "node_modules" ]);
    ( "a flag first does not turn the next word into a subcommand",
      [ "-f"; "pur" ],
      discards ~force:true [ "pur" ] );
    ( "-f before a subcommand name discards that name",
      [ "-f"; "undo" ],
      discards ~force:true [ "undo" ] );
  ]

let undo_cases =
  [
    ("undo without a target", [ "undo" ], undoes []);
    ("undo with a target", [ "undo"; "7f3a" ], undoes [ "7f3a" ]);
    ( "undo with several targets",
      [ "undo"; "9c1e"; "dist"; "b20d" ],
      undoes [ "9c1e"; "dist"; "b20d" ] );
    ( "undo takes a path as its target",
      [ "undo"; "src/foo.ts" ],
      undoes [ "src/foo.ts" ] );
    ( "undo -- lets the target look like a flag",
      [ "undo"; "--"; "--anywhere" ],
      undoes [ "--anywhere" ] );
    ("restore is a path, not a command", [ "restore" ], discards [ "restore" ]);
  ]

let list_cases =
  [
    ("list", [ "list" ], lists ());
    ("list --anywhere", [ "list"; "--anywhere" ], lists ~anywhere:true ());
    ("list has no --all", [ "list"; "--all" ], usage_error);
  ]

let purge_cases =
  [
    ("purge", [ "purge" ], purges []);
    ("purge -y", [ "purge"; "-y" ], purges ~yes:true []);
    ("purge --yes", [ "purge"; "--yes" ], purges ~yes:true []);
    ("purge --anywhere", [ "purge"; "--anywhere" ], purges ~anywhere:true []);
    ( "purge -y --anywhere",
      [ "purge"; "-y"; "--anywhere" ],
      purges ~yes:true ~anywhere:true [] );
    ( "purge with targets",
      [ "purge"; "9c1e"; "dist" ],
      purges [ "9c1e"; "dist" ] );
    ( "purge -y with a target",
      [ "purge"; "-y"; "9c1e" ],
      purges ~yes:true [ "9c1e" ] );
  ]

let usage_error_cases =
  [
    ("bare ddf is a usage error", [], usage_error);
    ("an unknown flag is a usage error", [ "--bogus" ], usage_error);
    ( "an unknown flag before a path is a usage error",
      [ "--bogus"; "a" ],
      usage_error );
    ("-f without a path is a usage error", [ "-f" ], usage_error);
    ("discard has no -i", [ "-i"; "a" ], usage_error);
    ("discard has no -y", [ "-y"; "a" ], usage_error);
    ( "an unknown flag on undo is a usage error",
      [ "undo"; "--bogus" ],
      usage_error );
    ("undo has no --anywhere", [ "undo"; "--anywhere" ], usage_error);
    ("undo has no -y", [ "undo"; "-y" ], usage_error);
    ("list takes no arguments", [ "list"; "x" ], usage_error);
    ("list has no --force", [ "list"; "--force" ], usage_error);
    ("purge has no -f", [ "purge"; "-f" ], usage_error);
    ("purge has no --expired", [ "purge"; "--expired" ], usage_error);
    ( "purge --anywhere with a target is a usage error",
      [ "purge"; "--anywhere"; "9c1e" ],
      usage_error );
  ]

let exit_zero_cases =
  [
    ("--help exits cleanly", [ "--help" ], exits_cleanly);
    ("--help=plain exits cleanly", [ "--help=plain" ], exits_cleanly);
    ("--version exits cleanly", [ "--version" ], exits_cleanly);
    ("undo --help exits cleanly", [ "undo"; "--help=plain" ], exits_cleanly);
    ("list --help exits cleanly", [ "list"; "--help=plain" ], exits_cleanly);
    ("purge --help exits cleanly", [ "purge"; "--help=plain" ], exits_cleanly);
    ("--help after a path exits cleanly", [ "a"; "--help=plain" ], exits_cleanly);
  ]

let parse_case (name, args, expected) =
  Alcotest.test_case name `Quick (fun () ->
      Alcotest.check result_t "parsed" expected
        (Cli.parse (Array.of_list ("ddf" :: args))))

let exit_code_for args =
  let ctx, _ = Test_support.ctx ~cwd:"/" ~home:"/" () in
  Cli.main ctx (Array.of_list ("ddf" :: args))

let main_case name args expected =
  Alcotest.test_case name `Quick (fun () ->
      Alcotest.(check int) "exit code" expected (exit_code_for args))

let a_leftover_ddf_gc_does_not_swallow_a_discard () =
  Test_support.with_tmp_dir (fun dir ->
      let path = Filename.concat dir "b" in
      Test_support.write_file path "b";
      let ctx, _ =
        Test_support.ctx
          ~env:[ ("DDF_GC", "1"); ("DDF_HOME", Filename.concat dir "s") ]
          ~cwd:dir ~home:dir ~argv:[ "ddf"; "b" ] ()
      in
      Alcotest.(check int) "exit code" 0 (Cli.main ctx [| "ddf"; "b" |]);
      Alcotest.(check bool) "discarded" false (Test_support.exists path))

module G = QCheck2.Gen

let word_gen =
  G.oneof_list
    [
      "a";
      "dist";
      "node_modules";
      "undo";
      "list";
      "purge";
      "pur";
      "-x";
      "-f";
      "--force";
      "--anywhere";
      "-y";
      "--";
      "-";
      "cafe";
      "7f3a";
      "./undo";
      "a b";
      "it's";
      "$HOME";
    ]

let command_gen =
  let open G in
  let words = list_size (int_range 0 3) word_gen in
  oneof
    [
      map2
        (fun force (p, ps) -> Command.Discard { force; paths = p :: ps })
        bool (pair word_gen words);
      map (fun targets -> Command.Undo { targets }) words;
      map (fun anywhere -> Command.List { anywhere }) bool;
      map3
        (fun yes anywhere targets ->
          Command.Purge
            { yes; anywhere; targets = (if anywhere then [] else targets) })
        bool bool words;
    ]

let render_parses_back =
  Test_support.qcheck "parse (render c) = c for any command" command_gen
    ~print:(fun c -> String.concat " " (Command.render c))
    (fun c -> Cli.parse (Array.of_list (Command.render c)) = Ok c)

let quotes_a_shell_word_only_when_needed () =
  Alcotest.(check string)
    "bare" "../home/Documents"
    (Command.shell_word "../home/Documents");
  Alcotest.(check string) "space" "'my dir'" (Command.shell_word "my dir");
  Alcotest.(check string) "empty" "''" (Command.shell_word "")

let () =
  Test_support.run "Cli"
    [
      ("discard", List.map parse_case discard_cases);
      ("undo", List.map parse_case undo_cases);
      ("list", List.map parse_case list_cases);
      ("purge", List.map parse_case purge_cases);
      ("usage errors", List.map parse_case usage_error_cases);
      ("help and version", List.map parse_case exit_zero_cases);
      ( "render",
        [
          render_parses_back;
          Alcotest.test_case "quotes a shell word only when needed" `Quick
            quotes_a_shell_word_only_when_needed;
        ] );
      ( "main",
        [
          main_case "main returns 2 for bare ddf" [] 2;
          main_case "main returns 2 for an unknown flag" [ "--bogus" ] 2;
          main_case "main returns 0 for --version" [ "--version" ] 0;
          main_case "main returns 0 for --help" [ "--help=plain" ] 0;
          Alcotest.test_case "a leftover DDF_GC does not swallow a discard"
            `Quick a_leftover_ddf_gc_does_not_swallow_a_discard;
        ] );
    ]
