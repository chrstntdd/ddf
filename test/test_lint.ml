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

type flag = {
  command : string;
  short : string option;
  long : string;
  doc : string;
}

let help_command = Str.regexp {|^  \$ \(ddf.*\) --help=plain$|}
let section = Str.regexp {|^  \([A-Z][A-Z ]*\)$|}
let flag_line = Str.regexp {|^         \(-\([a-z]\), \)?--\([a-z-]+\)|}
let doc_line = Str.regexp {|^             \(.*\)$|}

(* help.t is the help the binary prints: cram fails until it matches. *)
let flags_in_help lines =
  let finish = function
    | Some (f, doc) -> [ { f with doc = String.concat " " (List.rev doc) } ]
    | None -> []
  in
  let rec go ~command ~in_options pending acc = function
    | [] -> List.rev (finish pending @ acc)
    | line :: rest -> (
        let continue = go ~command ~in_options in
        if Str.string_match help_command line 0 then
          go ~command:(Str.matched_group 1 line) ~in_options:false None
            (finish pending @ acc)
            rest
        else if Str.string_match section line 0 then
          let header = Str.matched_group 1 line in
          go ~command
            ~in_options:(String.ends_with ~suffix:"OPTIONS" header)
            None
            (finish pending @ acc)
            rest
        else if in_options && Str.string_match flag_line line 0 then
          let short =
            match Str.matched_group 2 line with
            | s -> Some s
            | exception Not_found -> None
          in
          let flag =
            { command; short; long = Str.matched_group 3 line; doc = "" }
          in
          continue (Some (flag, [])) (finish pending @ acc) rest
        else
          match pending with
          | Some (f, doc) when Str.string_match doc_line line 0 ->
              continue (Some (f, Str.matched_group 1 line :: doc)) acc rest
          | _ -> continue None (finish pending @ acc) rest)
  in
  go ~command:"" ~in_options:false None [] lines

let disagreements key value flags =
  let keys = List.sort_uniq compare (List.filter_map key flags) in
  List.concat_map
    (fun k ->
      let variants =
        List.filter (fun f -> key f = Some k) flags
        |> List.map (fun f -> (value f, f.command))
      in
      match List.sort_uniq compare (List.map fst variants) with
      | [] | [ _ ] -> []
      | _ ->
          List.map
            (fun (v, command) -> Printf.sprintf "%s: %s in %s" k v command)
            variants)
    keys

let help_flags () =
  In_channel.with_open_bin "cram/help.t" In_channel.input_lines |> flags_in_help

let each_flag_means_one_thing () =
  let flags = help_flags () in
  Alcotest.(check bool) "parsed some flags" true (List.length flags > 8);
  Alcotest.(check (list string))
    "a long flag has one doc" []
    (disagreements (fun f -> Some f.long) (fun f -> f.doc) flags);
  Alcotest.(check (list string))
    "a long flag has one short form" []
    (disagreements
       (fun f -> Some f.long)
       (fun f -> Option.value f.short ~default:"none")
       flags);
  Alcotest.(check (list string))
    "a short flag has one long form" []
    (disagreements (fun f -> f.short) (fun f -> f.long) flags)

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
      ( "help",
        [
          Alcotest.test_case "each flag means one thing in every command" `Quick
            each_flag_means_one_thing;
        ] );
    ]
