open Ddf
module G = QCheck2.Gen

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

let is_lower_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

let near_ids =
  G.(
    let* id = map Ids.to_string Test_support.id_gen in
    let* i = int_bound 15 in
    let* c = oneof_list [ '0'; 'f'; 'A'; 'g'; '-' ] in
    oneof_list
      [
        id;
        String.sub id 0 i ^ String.sub id (i + 1) (15 - i);
        id ^ String.make 1 c;
        String.mapi (fun j x -> if j = i then c else x) id;
      ])

let of_string_accepts_exactly_16_lowercase_hex =
  Test_support.qcheck "of_string accepts exactly 16 lowercase hex characters"
    near_ids ~print:(Printf.sprintf "%S") (fun s ->
      let valid = String.length s = 16 && String.for_all is_lower_hex s in
      Option.map Ids.to_string (Ids.of_string s)
      = if valid then Some s else None)

let ids_with_duplicates =
  G.(
    let* ids = list_size (int_range 1 8) Test_support.id_gen in
    let+ extra = list_size (int_range 0 3) (oneof_list ids) in
    ids @ extra)

let print_ids ids = String.concat " " (List.map Ids.to_string ids)
let starts_with prefix id = String.starts_with ~prefix (Ids.to_string id)

let short_is_the_minimal_prefix_that_resolves_back =
  Test_support.qcheck "short is the minimal prefix that finds the ID again"
    ids_with_duplicates ~print:print_ids (fun all ->
      let short = Ids.shortener all in
      List.for_all
        (fun id ->
          let s = short id in
          let n = String.length s in
          let shorter = String.sub s 0 (n - 1) in
          n >= 4 && starts_with s id
          && Ids.find_prefix Fun.id all s = Ids.Unique id
          && (n = 4
             || List.exists (fun o -> o <> id && starts_with shorter o) all))
        all)

let find_prefix_model all prefix =
  if String.length prefix < 4 || not (String.for_all is_lower_hex prefix) then
    Ids.Missing
  else
    match List.sort_uniq compare (List.filter (starts_with prefix) all) with
    | [] -> Missing
    | [ id ] -> Unique id
    | ids -> Ambiguous ids

let find_prefix_matches_the_set_model =
  let gen =
    G.(
      let* all = ids_with_duplicates in
      let* id = oneof_list all in
      let* n = int_range 0 16 in
      let+ prefix =
        oneof
          [
            return (String.sub (Ids.to_string id) 0 n);
            string_size ~gen:(oneof_list [ '0'; 'a'; 'g'; 'A' ]) (int_range 0 6);
          ]
      in
      (all, prefix))
  in
  Test_support.qcheck "find_prefix matches the set of IDs the prefix starts" gen
    ~print:(fun (all, p) -> Printf.sprintf "%s / %S" (print_ids all) p)
    (fun (all, prefix) ->
      let sorted = function
        | Ids.Ambiguous ids -> Ids.Ambiguous (List.sort compare ids)
        | other -> other
      in
      sorted (Ids.find_prefix Fun.id all prefix) = find_prefix_model all prefix)

let an_id_outside_all_gets_a_prefix_none_of_all_shares =
  Test_support.qcheck "an ID outside all gets a prefix none of all shares"
    G.(pair ids_with_duplicates Test_support.id_gen)
    ~print:(fun (all, id) -> print_ids all ^ " / " ^ Ids.to_string id)
    (fun (all, id) ->
      let all = List.filter (fun o -> not (Ids.equal o id)) all in
      let s = Ids.shortener all id in
      String.length s >= 4
      && starts_with s id
      && not (List.exists (starts_with s) all))

let () =
  Test_support.run "Ids"
    [
      ( "ids",
        [
          Alcotest.test_case "generate" `Quick generate_is_valid_and_distinct;
          of_string_accepts_exactly_16_lowercase_hex;
          short_is_the_minimal_prefix_that_resolves_back;
          an_id_outside_all_gets_a_prefix_none_of_all_shares;
          find_prefix_matches_the_set_model;
        ] );
    ]
