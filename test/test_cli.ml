open Lib

let quote s = Printf.sprintf "%S" s
let quoted_list xs = "[" ^ String.concat "; " (List.map quote xs) ^ "]"

let show = function
  | Ok (Cli.Discard { interactive; yolo; paths }) ->
      Printf.sprintf "Discard { interactive = %b; yolo = %b; paths = %s }"
        interactive yolo (quoted_list paths)
  | Ok (Cli.Undo { anywhere; target }) ->
      Printf.sprintf "Undo { anywhere = %b; target = %s }" anywhere
        (match target with None -> "None" | Some t -> "Some " ^ quote t)
  | Ok (Cli.Restore { targets }) ->
      Printf.sprintf "Restore { targets = %s }" (quoted_list targets)
  | Ok (Cli.List { anywhere; all }) ->
      Printf.sprintf "List { anywhere = %b; all = %b }" anywhere all
  | Ok (Cli.Purge { yes; expired_only; quiet; targets }) ->
      Printf.sprintf
        "Purge { yes = %b; expired_only = %b; quiet = %b; targets = %s }" yes
        expired_only quiet (quoted_list targets)
  | Error code -> Printf.sprintf "Error %d" code

let result_t =
  Alcotest.testable (fun ppf r -> Format.pp_print_string ppf (show r)) ( = )

let discards ?(interactive = false) ?(yolo = false) paths =
  Ok (Cli.Discard { interactive; yolo; paths })

let undoes ?(anywhere = false) target = Ok (Cli.Undo { anywhere; target })
let restores targets = Ok (Cli.Restore { targets })

let lists ?(anywhere = false) ?(all = false) () =
  Ok (Cli.List { anywhere; all })

let purges ?(yes = false) ?(expired_only = false) ?(quiet = false) targets =
  Ok (Cli.Purge { yes; expired_only; quiet; targets })

let usage_error = Error 2
let exits_cleanly = Error 0

let discard_cases =
  [
    ("a plain path is discarded", [ "notes.txt" ], discards [ "notes.txt" ]);
    ( "several paths are all discarded",
      [ "a"; "b"; "c" ],
      discards [ "a"; "b"; "c" ] );
    ("-i sets interactive", [ "-i"; "a" ], discards ~interactive:true [ "a" ]);
    ("-y sets yolo", [ "-y"; "a" ], discards ~yolo:true [ "a" ]);
    ("--yolo sets yolo", [ "--yolo"; "a" ], discards ~yolo:true [ "a" ]);
    ( "-i and -y combine",
      [ "-i"; "-y"; "a" ],
      discards ~interactive:true ~yolo:true [ "a" ] );
    ( "short flags bundle",
      [ "-iy"; "a" ],
      discards ~interactive:true ~yolo:true [ "a" ] );
    ( "a flag may follow the path",
      [ "a"; "-i" ],
      discards ~interactive:true [ "a" ] );
    ("pur is a path, not purge", [ "pur" ], discards [ "pur" ]);
    ("und is a path, not undo", [ "und" ], discards [ "und" ]);
    ("lis is a path, not list", [ "lis" ], discards [ "lis" ]);
    ("rest is a path, not restore", [ "rest" ], discards [ "rest" ]);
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
      [ "-i"; "pur" ],
      discards ~interactive:true [ "pur" ] );
    ( "-y before a subcommand name discards that name",
      [ "-y"; "undo" ],
      discards ~yolo:true [ "undo" ] );
  ]

let undo_cases =
  [
    ("undo without a target", [ "undo" ], undoes None);
    ("undo with a target", [ "undo"; "7f3a" ], undoes (Some "7f3a"));
    ("undo --anywhere", [ "undo"; "--anywhere" ], undoes ~anywhere:true None);
    ( "undo --anywhere with a target",
      [ "undo"; "--anywhere"; "7f3a" ],
      undoes ~anywhere:true (Some "7f3a") );
    ( "undo accepts the flag after the target",
      [ "undo"; "7f3a"; "--anywhere" ],
      undoes ~anywhere:true (Some "7f3a") );
    ( "undo takes a path as its target",
      [ "undo"; "src/foo.ts" ],
      undoes (Some "src/foo.ts") );
    ( "undo -- lets the target look like a flag",
      [ "undo"; "--"; "--anywhere" ],
      undoes (Some "--anywhere") );
  ]

let restore_cases =
  [
    ("restore with one target", [ "restore"; "9c1e" ], restores [ "9c1e" ]);
    ( "restore with several targets",
      [ "restore"; "9c1e"; "dist"; "b20d" ],
      restores [ "9c1e"; "dist"; "b20d" ] );
    ("restore without a target is a usage error", [ "restore" ], usage_error);
  ]

let list_cases =
  [
    ("list", [ "list" ], lists ());
    ("list --anywhere", [ "list"; "--anywhere" ], lists ~anywhere:true ());
    ("list --all", [ "list"; "--all" ], lists ~all:true ());
    ( "list --anywhere --all",
      [ "list"; "--anywhere"; "--all" ],
      lists ~anywhere:true ~all:true () );
    ( "list --all --anywhere in either order",
      [ "list"; "--all"; "--anywhere" ],
      lists ~anywhere:true ~all:true () );
  ]

let purge_cases =
  [
    ("purge", [ "purge" ], purges []);
    ("purge -y", [ "purge"; "-y" ], purges ~yes:true []);
    ("purge --yes", [ "purge"; "--yes" ], purges ~yes:true []);
    ("purge --expired", [ "purge"; "--expired" ], purges ~expired_only:true []);
    ("purge --quiet", [ "purge"; "--quiet" ], purges ~quiet:true []);
    ( "purge with targets",
      [ "purge"; "9c1e"; "dist" ],
      purges [ "9c1e"; "dist" ] );
    ( "purge with every flag and a target",
      [ "purge"; "-y"; "--expired"; "--quiet"; "9c1e" ],
      purges ~yes:true ~expired_only:true ~quiet:true [ "9c1e" ] );
    ( "the GC invocation parses",
      [ "purge"; "--expired"; "--quiet" ],
      purges ~expired_only:true ~quiet:true [] );
  ]

let usage_error_cases =
  [
    ("bare ddf is a usage error", [], usage_error);
    ("an unknown flag is a usage error", [ "--bogus" ], usage_error);
    ( "an unknown flag before a path is a usage error",
      [ "--bogus"; "a" ],
      usage_error );
    ("-i without a path is a usage error", [ "-i" ], usage_error);
    ("-y without a path is a usage error", [ "-y" ], usage_error);
    ( "an unknown flag on undo is a usage error",
      [ "undo"; "--bogus" ],
      usage_error );
    ("undo takes at most one target", [ "undo"; "a"; "b" ], usage_error);
    ("undo has no -y", [ "undo"; "-y" ], usage_error);
    ("list takes no arguments", [ "list"; "x" ], usage_error);
    ("list has no --yolo", [ "list"; "--yolo" ], usage_error);
    ("purge has no --yolo", [ "purge"; "--yolo" ], usage_error);
    ("purge has no -i", [ "purge"; "-i" ], usage_error);
    ( "restore --bogus is a usage error",
      [ "restore"; "--bogus"; "a" ],
      usage_error );
  ]

let exit_zero_cases =
  [
    ("--help exits cleanly", [ "--help" ], exits_cleanly);
    ("--help=plain exits cleanly", [ "--help=plain" ], exits_cleanly);
    ("--version exits cleanly", [ "--version" ], exits_cleanly);
    ("undo --help exits cleanly", [ "undo"; "--help=plain" ], exits_cleanly);
    ( "restore --help exits cleanly",
      [ "restore"; "--help=plain" ],
      exits_cleanly );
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

let () =
  Alcotest.run "Cli"
    [
      ("discard", List.map parse_case discard_cases);
      ("undo", List.map parse_case undo_cases);
      ("restore", List.map parse_case restore_cases);
      ("list", List.map parse_case list_cases);
      ("purge", List.map parse_case purge_cases);
      ("usage errors", List.map parse_case usage_error_cases);
      ("help and version", List.map parse_case exit_zero_cases);
      ( "main",
        [
          main_case "main returns 2 for bare ddf" [] 2;
          main_case "main returns 2 for an unknown flag" [ "--bogus" ] 2;
          main_case "main returns 0 for --version" [ "--version" ] 0;
          main_case "main returns 0 for --help" [ "--help=plain" ] 0;
        ] );
    ]
