let lib_dir = "../lib"

let ml_files () =
  Sys.readdir lib_dir |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".ml")
  |> List.sort compare

let read path = In_channel.with_open_bin path In_channel.input_all

let string_literals source =
  let n = String.length source in
  let rec scan i acc =
    if i >= n then List.rev acc
    else if source.[i] = '"' then literal (i + 1) (Buffer.create 32) acc
    else scan (i + 1) acc
  and literal i buf acc =
    if i >= n then List.rev acc
    else
      match source.[i] with
      | '"' -> scan (i + 1) (Buffer.contents buf :: acc)
      | '\\' when i + 1 < n ->
          Buffer.add_char buf source.[i + 1];
          literal (i + 2) buf acc
      | c ->
          Buffer.add_char buf c;
          literal (i + 1) buf acc
  in
  scan 0 []

let suggests_a_command =
  let words = String.concat {|\|\|} ("-" :: Lib.Command.subcommands) in
  Str.regexp
    (Printf.sprintf {|\(.*[^a-z_]\)?\(ddf \(%s\)\|-[a-z]\b\|--[a-z]\)|} words)

(* Arguments to other programs, not ddf flags. *)
let foreign_flags = [ ("store.ml", "-s") ]

let hand_typed_commands () =
  ml_files ()
  |> List.filter (fun f -> not (List.mem f [ "cli.ml"; "command.ml" ]))
  |> List.concat_map (fun f ->
         string_literals (read (Filename.concat lib_dir f))
         |> List.filter (fun s ->
                Str.string_match suggests_a_command s 0
                && not (List.mem (f, s) foreign_flags))
         |> List.map (fun s -> Printf.sprintf "%s: %S" f s))

let no_hand_typed_commands () =
  Alcotest.(check (list string))
    "build a Command.t and render it instead" [] (hand_typed_commands ())

let contains ~sub s =
  let n = String.length sub in
  let rec at i =
    i + n <= String.length s && (String.sub s i n = sub || at (i + 1))
  in
  at 0

let process_wiring = [ "env.ml"; "ctx.ml" ]

let env_reads_outside_env () =
  ml_files ()
  |> List.filter (fun f -> not (List.mem f process_wiring))
  |> List.filter (fun f ->
         contains ~sub:"getenv" (read (Filename.concat lib_dir f)))

let env_var_name = Str.regexp {|\(DDF\|XDG\)_[A-Z_]+|}

let env_names_in text =
  let rec from pos acc =
    match Str.search_forward env_var_name text pos with
    | exception Not_found -> List.rev acc
    | at -> from (at + 1) (Str.matched_string text :: acc)
  in
  List.sort_uniq compare (from 0 [])

let names vars = List.map (fun (v : Lib.Env.t) -> v.name) vars

let unknown_env_names ~known path =
  env_names_in (read path)
  |> List.filter (fun name -> not (List.mem name known))
  |> List.map (fun name -> Printf.sprintf "%s: %s" path name)

let env_is_read_only_through_env () =
  Alcotest.(check (list string))
    "read a variable with Env.get" [] (env_reads_outside_env ());
  Alcotest.(check (list string))
    "name a variable through Env" []
    (ml_files ()
    |> List.filter (fun f -> f <> "env.ml")
    |> List.concat_map (fun f ->
           string_literals (read (Filename.concat lib_dir f))
           |> List.concat_map env_names_in
           |> List.map (fun name -> Printf.sprintf "%s: %s" f name)))

let docs_name_only_known_env_vars () =
  Alcotest.(check (list string))
    "the README names no internal variable" []
    (unknown_env_names ~known:(names Lib.Env.user_facing) "../README.md");
  Alcotest.(check (list string))
    "the spec names only variables in Env" []
    (unknown_env_names ~known:(names Lib.Env.all) "../docs/undo-stack.md")

let () =
  Alcotest.run "Lint"
    [
      ( "lib",
        [
          Alcotest.test_case "no ddf command or flag is typed by hand" `Quick
            no_hand_typed_commands;
          Alcotest.test_case "the environment is read only through Env" `Quick
            env_is_read_only_through_env;
          Alcotest.test_case "docs name only variables Env knows" `Quick
            docs_name_only_known_env_vars;
        ] );
    ]
