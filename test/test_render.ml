open Lib

let now = 1_700_000_000.
let retention = 3. *. 86400.
let minute = 60.
let hour = 3600.
let day = 86400.
let cwd = "/work/proj"

let id prefix =
  match
    Ids.of_string (prefix ^ String.make (16 - String.length prefix) '0')
  with
  | Some id -> id
  | None -> invalid_arg ("not hex: " ^ prefix)

let store = Store.of_root Store.Global "/graveyard-root"

let op ?(ago = minute) ~id:op_id ~argv items =
  let discarded_at = now -. ago in
  let item (status, item_id, src) =
    {
      Ledger.item_id = id item_id;
      op_id = id op_id;
      src;
      dest =
        "/graveyard-root/graveyard/" ^ item_id ^ "/" ^ Filename.basename src;
      discarded_at;
      argv;
      status;
      store;
    }
  in
  {
    Ledger.op_id = id op_id;
    argv;
    discarded_at;
    store;
    items = List.map item items;
  }

let render ?(all = false) ?(is_dir = fun _ -> false) ops =
  Render.list ~now ~cwd ~retention ~all ~is_dir ops

let check_lines expected actual =
  Alcotest.(check (list string)) "lines" expected actual

let ago_cases =
  [
    ("a moment ago is just now", 0., "just now");
    ("59 seconds is still just now", 59., "just now");
    ("a future timestamp is just now", -30., "just now");
    ("60 seconds is 1m", 60., "1m ago");
    ("59m59s is 59m", (59. *. minute) +. 59., "59m ago");
    ("60 minutes is 1h", 60. *. minute, "1h ago");
    ("23h is 23h", 23. *. hour, "23h ago");
    ("23h59m59s is 23h", (23. *. hour) +. (59. *. minute) +. 59., "23h ago");
    ("24h is 1d", 24. *. hour, "1d ago");
    ("3 days is 3d", 3. *. day, "3d ago");
  ]

let expires_in_cases =
  [
    ("exactly at expiry is expired", 0., "expired");
    ("past expiry is expired", -1., "expired");
    ("long past expiry is expired", -5. *. day, "expired");
    ("1 second left is under a minute", 1., "<1m");
    ("59 seconds left is under a minute", 59., "<1m");
    ("60 seconds left is 1m", 60., "1m");
    ("12 minutes left is 12m", 12. *. minute, "12m");
    ("59m59s left is 59m", (59. *. minute) +. 59., "59m");
    ("60 minutes left is 1h 0m", 60. *. minute, "1h 0m");
    ("5h10m left is 5h 10m", (5. *. hour) +. (10. *. minute), "5h 10m");
    ( "23h59m59s left is 23h 59m",
      (23. *. hour) +. (59. *. minute) +. 59.,
      "23h 59m" );
    ("24h left is 1d 0h", 24. *. hour, "1d 0h");
    ( "2d23h55m left is 2d 23h",
      (2. *. day) +. (23. *. hour) +. (55. *. minute),
      "2d 23h" );
    ("3 days left is 3d 0h", 3. *. day, "3d 0h");
  ]

let time_case check (name, seconds, expected) =
  Alcotest.test_case name `Quick (fun () -> check seconds expected)

let check_ago elapsed expected =
  Alcotest.(check string) "ago" expected (Render.ago ~now (now -. elapsed))

let check_expires_in left expected =
  Alcotest.(check string)
    "expires_in" expected
    (Render.expires_in ~now ~expires_at:(now +. left))

let restorable = Ledger.Restorable

let reproduces_the_spec_example () =
  let dist =
    op
      ~ago:((4. *. minute) +. 10.)
      ~id:"7f3a" ~argv:"ddf dist build"
      [
        (restorable, "9c1e", "/work/proj/dist");
        (restorable, "b20d", "/work/proj/build");
      ]
  in
  let modules =
    op
      ~ago:((2. *. hour) +. (30. *. minute))
      ~id:"2e88" ~argv:"ddf node_modules"
      [ (restorable, "41fa", "/work/proj/node_modules") ]
  in
  check_lines
    [
      "op 7f3a · 4m ago · expires in 2d 23h · ddf dist build";
      "  9c1e  dist/";
      "  b20d  build/";
      "op 2e88 · 2h ago · expires in 2d 21h · ddf node_modules";
      "  41fa  node_modules/";
    ]
    (render ~is_dir:(fun _ -> true) [ dist; modules ])

let marks_only_directories_with_a_trailing_slash () =
  let o =
    op ~id:"7f3a" ~argv:"ddf notes.txt app"
      [
        (restorable, "9c1e", "/work/proj/notes.txt");
        (restorable, "b20d", "/work/proj/app");
      ]
  in
  check_lines
    [
      "op 7f3a · 1m ago · expires in 2d 23h · ddf notes.txt app";
      "  9c1e  notes.txt";
      "  b20d  app/";
    ]
    (render ~is_dir:(fun dest -> Filename.basename dest = "app") [ o ])

let asks_is_dir_about_the_graveyard_path () =
  let asked = ref [] in
  let o =
    op ~id:"7f3a" ~argv:"ddf a" [ (restorable, "9c1e", "/work/proj/a") ]
  in
  ignore
    (render
       ~is_dir:(fun dest ->
         asked := dest :: !asked;
         false)
       [ o ]);
  Alcotest.(check (list string))
    "dest queried"
    [ "/graveyard-root/graveyard/9c1e/a" ]
    !asked

let shows_a_path_outside_cwd_as_absolute () =
  let o =
    op ~id:"7f3a" ~argv:"ddf x"
      [
        (restorable, "9c1e", "/var/log/x.log");
        (restorable, "b20d", "/work/proj/sub/y.log");
      ]
  in
  check_lines
    [
      "op 7f3a · 1m ago · expires in 2d 23h · ddf x";
      "  9c1e  /var/log/x.log";
      "  b20d  sub/y.log";
    ]
    (render [ o ])

let treats_a_sibling_sharing_the_cwd_name_prefix_as_outside () =
  let o =
    op ~id:"7f3a" ~argv:"ddf x" [ (restorable, "9c1e", "/work/proj-old/x") ]
  in
  check_lines
    [
      "op 7f3a · 1m ago · expires in 2d 23h · ddf x"; "  9c1e  /work/proj-old/x";
    ]
    (render [ o ])

let grows_short_ids_when_items_share_a_prefix () =
  let o =
    op ~id:"7f3a" ~argv:"ddf a b"
      [
        (restorable, "ab12c", "/work/proj/a");
        (restorable, "ab12d", "/work/proj/b");
      ]
  in
  check_lines
    [
      "op 7f3a · 1m ago · expires in 2d 23h · ddf a b";
      "  ab12c  a";
      "  ab12d  b";
    ]
    (render [ o ])

let grows_short_ids_when_op_ids_share_a_prefix () =
  let first =
    op ~id:"ab12c" ~argv:"ddf a" [ (restorable, "1111", "/work/proj/a") ]
  in
  let second =
    op ~ago:(2. *. minute) ~id:"ab12d" ~argv:"ddf b"
      [ (restorable, "2222", "/work/proj/b") ]
  in
  check_lines
    [
      "op ab12c · 1m ago · expires in 2d 23h · ddf a";
      "  1111  a";
      "op ab12d · 2m ago · expires in 2d 23h · ddf b";
      "  2222  b";
    ]
    (render [ first; second ])

let grows_short_ids_for_a_prefix_shared_with_a_hidden_item () =
  let o =
    op ~id:"7f3a" ~argv:"ddf a b"
      [
        (restorable, "ab12c", "/work/proj/a");
        (Ledger.Restored, "ab12d", "/work/proj/b");
      ]
  in
  check_lines
    [ "op 7f3a · 1m ago · expires in 2d 23h · ddf a b"; "  ab12c  a" ]
    (render [ o ])

let mixed_status_op () =
  op ~ago:hour ~id:"7f3a" ~argv:"ddf a b c d"
    [
      (restorable, "1001", "/work/proj/a");
      (Ledger.Restored, "2002", "/work/proj/b");
      (Ledger.Expired, "3003", "/work/proj/c");
      (Ledger.Purged, "4004", "/work/proj/d");
    ]

let lists_only_restorable_items_by_default () =
  check_lines
    [ "op 7f3a · 1h ago · expires in 2d 23h · ddf a b c d"; "  1001  a" ]
    (render [ mixed_status_op () ])

let shows_every_status_after_the_path_with_all () =
  check_lines
    [
      "op 7f3a · 1h ago · expires in 2d 23h · ddf a b c d";
      "  1001  a  restorable";
      "  2002  b  restored";
      "  3003  c  expired";
      "  4004  d  purged";
    ]
    (render ~all:true [ mixed_status_op () ])

let puts_the_slash_before_the_status_with_all () =
  check_lines
    [
      "op 7f3a · 1h ago · expires in 2d 23h · ddf a b c d";
      "  1001  a/  restorable";
      "  2002  b/  restored";
      "  3003  c/  expired";
      "  4004  d/  purged";
    ]
    (render ~all:true ~is_dir:(fun _ -> true) [ mixed_status_op () ])

let drops_an_op_whose_items_are_all_restored () =
  let restored =
    op ~id:"7f3a" ~argv:"ddf a" [ (Ledger.Restored, "1001", "/work/proj/a") ]
  in
  let live =
    op ~ago:(2. *. minute) ~id:"2e88" ~argv:"ddf b"
      [ (restorable, "2002", "/work/proj/b") ]
  in
  check_lines
    [ "op 2e88 · 2m ago · expires in 2d 23h · ddf b"; "  2002  b" ]
    (render [ restored; live ])

let keeps_an_op_whose_items_are_all_restored_with_all () =
  let restored =
    op ~id:"7f3a" ~argv:"ddf a" [ (Ledger.Restored, "1001", "/work/proj/a") ]
  in
  check_lines
    [ "op 7f3a · 1m ago · expires in 2d 23h · ddf a"; "  1001  a  restored" ]
    (render ~all:true [ restored ])

let says_expired_in_the_header_past_retention () =
  let o =
    op
      ~ago:((3. *. day) +. hour)
      ~id:"7f3a" ~argv:"ddf a"
      [ (Ledger.Expired, "1001", "/work/proj/a") ]
  in
  check_lines
    [ "op 7f3a · 3d ago · expired · ddf a"; "  1001  a  expired" ]
    (render ~all:true [ o ])

let renders_no_lines_for_no_ops () = check_lines [] (render [])

let () =
  Alcotest.run "Render"
    [
      ("ago", List.map (time_case check_ago) ago_cases);
      ("expires_in", List.map (time_case check_expires_in) expires_in_cases);
      ( "list",
        [
          Alcotest.test_case "reproduces the spec example" `Quick
            reproduces_the_spec_example;
          Alcotest.test_case "marks only directories with a trailing slash"
            `Quick marks_only_directories_with_a_trailing_slash;
          Alcotest.test_case "asks is_dir about the graveyard path" `Quick
            asks_is_dir_about_the_graveyard_path;
          Alcotest.test_case "shows a path outside cwd as absolute" `Quick
            shows_a_path_outside_cwd_as_absolute;
          Alcotest.test_case
            "treats a sibling sharing the cwd name prefix as outside" `Quick
            treats_a_sibling_sharing_the_cwd_name_prefix_as_outside;
          Alcotest.test_case "grows short ids when items share a prefix" `Quick
            grows_short_ids_when_items_share_a_prefix;
          Alcotest.test_case "grows short ids when op ids share a prefix" `Quick
            grows_short_ids_when_op_ids_share_a_prefix;
          Alcotest.test_case
            "grows short ids for a prefix shared with a hidden item" `Quick
            grows_short_ids_for_a_prefix_shared_with_a_hidden_item;
          Alcotest.test_case "lists only restorable items by default" `Quick
            lists_only_restorable_items_by_default;
          Alcotest.test_case "shows every status after the path with all" `Quick
            shows_every_status_after_the_path_with_all;
          Alcotest.test_case "puts the slash before the status with all" `Quick
            puts_the_slash_before_the_status_with_all;
          Alcotest.test_case "drops an op whose items are all restored" `Quick
            drops_an_op_whose_items_are_all_restored;
          Alcotest.test_case "keeps an op whose items are all restored with all"
            `Quick keeps_an_op_whose_items_are_all_restored_with_all;
          Alcotest.test_case "says expired in the header past retention" `Quick
            says_expired_in_the_header_past_retention;
          Alcotest.test_case "renders no lines for no ops" `Quick
            renders_no_lines_for_no_ops;
        ] );
    ]
