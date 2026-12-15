open Lib

let id s = Option.get (Ids.of_string s)
let a = id "7f3a000000000000"
let b = id "7f3b000000000000"
let c = id "7f3a9c0000000000"

let generate_is_valid_and_distinct () =
  let ids = List.init 50 (fun _ -> Ids.generate ()) in
  List.iter
    (fun i ->
      Alcotest.(check bool)
        "round-trips through of_string" true
        (Ids.of_string (Ids.to_string i) = Some i))
    ids;
  Alcotest.(check int)
    "50 generated ids are distinct" 50
    (List.length (List.sort_uniq compare ids))

let of_string_rejects_bad_input () =
  List.iter
    (fun s ->
      Alcotest.(check bool)
        (Printf.sprintf "%S rejected" s)
        true
        (Ids.of_string s = None))
    [ ""; "7f3a"; "7F3A000000000000"; "7f3a00000000000g"; "7f3a0000000000000" ]

let short_is_min_four_and_unique () =
  Alcotest.(check string)
    "lone id shows 4 chars" "7f3a" (Ids.short ~all:[ a ] a);
  Alcotest.(check string) "differs at char 4" "7f3a" (Ids.short ~all:[ a; b ] a);
  Alcotest.(check string)
    "shares 5 chars with c" "7f3a0"
    (Ids.short ~all:[ a; b; c ] a);
  Alcotest.(check string)
    "c needs 5 chars" "7f3a9"
    (Ids.short ~all:[ a; b; c ] c)

let lookup =
  Alcotest.testable
    (fun ppf -> function
      | Ids.Unique v -> Fmt.pf ppf "Unique %s" (Ids.to_string v)
      | Ambiguous vs ->
          Fmt.pf ppf "Ambiguous [%s]"
            (String.concat "; " (List.map Ids.to_string vs))
      | Missing -> Fmt.string ppf "Missing")
    ( = )

let find_prefix_cases () =
  let all = [ a; b; c ] in
  let find = Ids.find_prefix Fun.id all in
  Alcotest.check lookup "unique" (Ids.Unique b) (find "7f3b");
  Alcotest.check lookup "ambiguous" (Ids.Ambiguous [ a; c ]) (find "7f3a");
  Alcotest.check lookup "longer prefix disambiguates" (Ids.Unique c)
    (find "7f3a9");
  Alcotest.check lookup "under 4 chars" Ids.Missing (find "7f3");
  Alcotest.check lookup "no match" Ids.Missing (find "0000");
  Alcotest.check lookup "non-hex is not an id" Ids.Missing (find "dist");
  Alcotest.check lookup "duplicates count once" (Ids.Unique b)
    (Ids.find_prefix Fun.id [ b; b ] "7f3b")

let () =
  Alcotest.run "Ids"
    [
      ( "ids",
        [
          Alcotest.test_case "generate" `Quick generate_is_valid_and_distinct;
          Alcotest.test_case "of_string" `Quick of_string_rejects_bad_input;
          Alcotest.test_case "short" `Quick short_is_min_four_and_unique;
          Alcotest.test_case "find_prefix" `Quick find_prefix_cases;
        ] );
    ]
