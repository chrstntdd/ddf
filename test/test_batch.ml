(* One discard batch that names overlapping paths: a directory and something
   inside it, or the same path twice. Discard then undo must give back the tree
   exactly as it was, whatever the order and spelling of the arguments. *)

open Ddf
module T = Test_support

let ( // ) = Filename.concat

type world = { home : string; cwd : string; root : string }

let with_world f =
  T.with_tmp_dir (fun tmp ->
      let w =
        { home = tmp // "home"; cwd = tmp // "work"; root = tmp // "store" }
      in
      T.mkdir_p w.home;
      T.mkdir_p w.cwd;
      f w)

type run = { code : int; err : string list }

let run_cmd w ~argv f =
  let ctx, io =
    T.ctx ~env:[ ("DDF_HOME", w.root) ] ~argv ~cwd:w.cwd ~home:w.home ()
  in
  let code = Ctx.Exit_code.to_int (f ctx) in
  { code; err = T.lines io.err }

let discard w args =
  run_cmd w ~argv:("ddf" :: args) (fun ctx ->
      Cmd_discard.run ctx ~force:false args)

let undo w = run_cmd w ~argv:[ "ddf"; "undo" ] (fun ctx -> Cmd_undo.run ctx [])

let events w =
  match Events.read (w.root // "ddf.db") with
  | Ok events -> List.map (fun (e : Events.t) -> e.event) events
  | Error e -> failwith e

let count kind w =
  List.length (List.filter (fun (e : Events.draft) -> e.kind = kind) (events w))

let check_int = Alcotest.(check int)
let check_strings = Alcotest.(check (list string))
let headers r = T.headers r.err

(* app/node_modules/pkg/node_modules/dep/index.js, plus a sibling whose name
   sorts between a directory and its children: "node_modules-cache". *)
let nested =
  T.
    [
      Dir
        ( "node_modules",
          [
            Dir
              ( "pkg",
                [
                  File ("package.json", "{}");
                  Dir
                    ( "node_modules",
                      [ Dir ("dep", [ File ("index.js", "hi") ]) ] );
                ] );
          ] );
      Dir ("node_modules-cache", [ File ("blob", "b") ]);
      File ("README", "r");
    ]

(* Discard [args] in one batch, then undo once. The batch must succeed with
   [items] discarded events and no failure, and undo must restore the tree. *)
let round_trip ?(items = 1) w args =
  T.build w.cwd nested;
  let before = T.snapshot w.cwd in
  let d = discard w args in
  check_strings "no reports from the discard" [] (headers d);
  check_int "discard exit code" 0 d.code;
  check_int "discarded events" items (count Discarded w);
  check_int "discard_failed events" 0 (count Discard_failed w);
  let u = undo w in
  check_strings "no reports from the undo" [] (headers u);
  check_int "undo exit code" 0 u.code;
  check_strings "tree after undo" before (T.snapshot w.cwd)

let test_parent_then_child () =
  with_world (fun w ->
      round_trip w [ "node_modules"; "node_modules/pkg/node_modules" ])

let test_child_then_parent () =
  with_world (fun w ->
      round_trip w [ "node_modules/pkg/node_modules"; "node_modules" ])

let test_find_order () =
  with_world (fun w ->
      round_trip w
        [
          "./node_modules";
          "./node_modules/pkg/node_modules";
          "./node_modules/pkg";
        ])

let test_same_path_twice () =
  with_world (fun w -> round_trip w [ "node_modules"; "node_modules" ])

let test_same_path_spelled_differently () =
  with_world (fun w ->
      round_trip w
        [ "node_modules"; "./node_modules/"; w.cwd // "node_modules" ])

let test_sibling_prefix_is_not_nested () =
  with_world (fun w ->
      round_trip ~items:2 w
        [
          "node_modules"; "node_modules-cache"; "node_modules/pkg/node_modules";
        ])

let test_file_inside_discarded_dir () =
  with_world (fun w ->
      round_trip w [ "node_modules/pkg/package.json"; "node_modules" ])

(* Logs written before batches were collapsed can hold one op whose items nest.
   Write such an op by hand, child first as the old code did, and undo it. *)
let test_undo_repairs_a_split_op () =
  with_world (fun w ->
      let store = Store.of_root Store.Env w.root in
      let graveyard = Paths.to_string store.graveyard in
      T.mkdir_p graveyard;
      let op = Ids.generate () in
      let parent = w.cwd // "node_modules" in
      let child = parent // "pkg" // "node_modules" in
      let place src build_contents =
        let item = Ids.generate () in
        let dir = graveyard // Ids.to_string item in
        Unix.mkdir dir 0o755;
        let dest = dir // Filename.basename src in
        Unix.mkdir dest 0o755;
        build_contents dest;
        (item, dest)
      in
      let child_item, child_dest =
        place child (fun d ->
            T.build d T.[ Dir ("dep", [ File ("index.js", "hi") ]) ])
      in
      let parent_item, parent_dest =
        place parent (fun d ->
            T.build d T.[ Dir ("pkg", [ File ("package.json", "{}") ]) ])
      in
      let draft ~ts item src dest : Events.draft =
        {
          ts;
          op_id = op;
          item_id = Some item;
          kind = Discarded;
          src = Some src;
          dest = Some dest;
          cwd = w.cwd;
          argv = "ddf node_modules/pkg/node_modules node_modules";
          detail = None;
        }
      in
      (match
         Events.with_db store.db (fun db ->
             Result.bind
               (Events.append db
                  (draft ~ts:1_699_999_000. child_item child child_dest))
               (fun () ->
                 Events.append db
                   (draft ~ts:1_699_999_000. parent_item parent parent_dest)))
       with
      | Ok (Ok ()) -> ()
      | Ok (Error e) | Error e -> failwith e);
      let u = undo w in
      check_strings "no reports" [] (headers u);
      check_int "exit code" 0 u.code;
      check_strings "tree after undo"
        [
          "d node_modules";
          "d node_modules/pkg";
          "d node_modules/pkg/node_modules";
          "d node_modules/pkg/node_modules/dep";
          "f node_modules/pkg/node_modules/dep/index.js = hi";
          "f node_modules/pkg/package.json = {}";
        ]
        (T.snapshot w.cwd))

(* The property: random trees, random overlapping picks in random order and
   spelling. The oracle for the item count is the naive pairwise check. *)

let names = [ "node_modules"; "pkg"; "a"; "a-b"; "a.b" ]

let rec children depth =
  let open QCheck2.Gen in
  let entry name =
    let file = (2, return (Some (T.File (name, name)))) in
    let none = (2, return None) in
    if depth > 0 then
      let dir =
        (3, map (fun kids -> Some (T.Dir (name, kids))) (children (depth - 1)))
      in
      oneof_weighted [ none; file; dir ]
    else oneof_weighted [ none; file ]
  in
  map (List.filter_map Fun.id) (flatten_list (List.map entry names))

let rec paths prefix = function
  | [] -> []
  | T.File (n, _) :: rest | T.Link (n, _) :: rest ->
      (prefix ^ n, false) :: paths prefix rest
  | T.Dir (n, kids) :: rest ->
      ((prefix ^ n, true) :: paths (prefix ^ n ^ "/") kids) @ paths prefix rest

type case = { tree : T.tree list; picks : (string * bool * int) list }

let case_gen =
  let open QCheck2.Gen in
  let* kids = children 3 in
  let tree = [ T.Dir ("node_modules", kids) ] in
  let all = paths "" tree in
  let+ picks =
    list_size (int_range 1 8)
      (map2
         (fun (p, is_dir) spelling -> (p, is_dir, spelling))
         (oneof_list all) (int_bound 3))
  in
  { tree; picks }

let spell cwd (p, is_dir, spelling) =
  match spelling with
  | 0 -> p
  | 1 -> "./" ^ p
  | 2 when is_dir -> p ^ "/"
  | _ -> cwd // p

let expected_items picks =
  let distinct =
    List.sort_uniq String.compare (List.map (fun (p, _, _) -> p) picks)
  in
  let covered p =
    List.exists (fun q -> String.starts_with ~prefix:(q ^ "/") p) distinct
  in
  List.length (List.filter (fun p -> not (covered p)) distinct)

let print_case c =
  Printf.sprintf "tree: %s\nargs: %s" (T.pp_tree c.tree)
    (String.concat " "
       (List.map (fun (p, _, s) -> Printf.sprintf "%s(%d)" p s) c.picks))

let prop_round_trip c =
  with_world (fun w ->
      T.build w.cwd c.tree;
      let before = T.snapshot w.cwd in
      let d = discard w (List.map (spell w.cwd) c.picks) in
      let u = undo w in
      d.code = 0
      && count Discarded w = expected_items c.picks
      && count Discard_failed w = 0
      && u.code = 0
      && T.snapshot w.cwd = before)

let () =
  Test_support.run "Batch"
    [
      ( "overlapping paths",
        [
          Alcotest.test_case "parent, then child" `Quick test_parent_then_child;
          Alcotest.test_case "child, then parent" `Quick test_child_then_parent;
          Alcotest.test_case "find's order, three levels" `Quick test_find_order;
          Alcotest.test_case "same path twice" `Quick test_same_path_twice;
          Alcotest.test_case "same path, three spellings" `Quick
            test_same_path_spelled_differently;
          Alcotest.test_case "a-b sorts between a and a/b" `Quick
            test_sibling_prefix_is_not_nested;
          Alcotest.test_case "file inside a discarded dir" `Quick
            test_file_inside_discarded_dir;
          Alcotest.test_case "undo of a split op from an old log" `Quick
            test_undo_repairs_a_split_op;
        ] );
      ( "properties",
        [
          T.qcheck ~count:150 "discard then undo restores the tree" case_gen
            ~print:print_case prop_round_trip;
        ] );
    ]
