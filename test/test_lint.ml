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
  let words = String.concat {|\|\|} ("-" :: Ddf.Command.subcommands) in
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

let names vars = List.map (fun (v : Ddf.Env.t) -> v.name) vars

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
    (unknown_env_names ~known:(names Ddf.Env.user_facing) "../README.md");
  Alcotest.(check (list string))
    "the spec names only variables in Env" []
    (unknown_env_names ~known:(names Ddf.Env.all) "../docs/undo-stack.md")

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

let fence = Str.regexp {|^ *```|}

let code_lines path =
  let rec go inside acc = function
    | [] -> List.rev acc
    | line :: rest when Str.string_match fence line 0 ->
        go (not inside) acc rest
    | line :: rest -> go inside (if inside then line :: acc else acc) rest
  in
  go false [] (In_channel.with_open_bin path In_channel.input_lines)

(* Splits like sh: quotes group, and $(...) stays one word. *)
let shell_words line =
  let n = String.length line in
  let words = ref [] and word = Buffer.create 16 and started = ref false in
  let flush () =
    if !started then words := Buffer.contents word :: !words;
    Buffer.clear word;
    started := false
  in
  let add c =
    Buffer.add_char word c;
    started := true
  in
  let rec plain i =
    if i < n then
      match line.[i] with
      | ' ' | '\t' ->
          flush ();
          plain (i + 1)
      | ('\'' | '"') as q ->
          started := true;
          quoted q (i + 1)
      | '$' when i + 1 < n && line.[i + 1] = '(' ->
          add '$';
          subshell 0 (i + 1)
      | c ->
          add c;
          plain (i + 1)
  and quoted q i =
    if i < n then
      if line.[i] = q then plain (i + 1)
      else (
        add line.[i];
        quoted q (i + 1))
  and subshell depth i =
    if i < n then (
      let c = line.[i] in
      add c;
      match c with
      | '(' -> subshell (depth + 1) (i + 1)
      | ')' when depth = 1 -> plain (i + 1)
      | ')' -> subshell (depth - 1) (i + 1)
      | _ -> subshell depth (i + 1))
  in
  plain 0;
  flush ();
  List.rev !words

let runs_ddf = function
  | program :: _ -> List.mem (Filename.basename program) [ "ddf"; "ddf.exe" ]
  | [] -> false

let ddf_commands path =
  code_lines path
  |> List.map (fun line ->
         let line = String.trim line in
         if String.starts_with ~prefix:"$ " line then
           String.sub line 2 (String.length line - 2)
         else line)
  |> List.filter_map (fun line ->
         let words = shell_words line in
         if runs_ddf words then Some (line, words) else None)

let unparsable_commands path =
  ddf_commands path
  |> List.filter (fun (_, words) ->
         match Ddf.Cli.parse (Array.of_list words) with
         | Ok _ | Error `Ok -> false
         | Error (`Failed | `Usage) -> true)
  |> List.map (fun (line, _) -> Printf.sprintf "%s: %s" path line)

let docs_show_only_commands_ddf_accepts () =
  let docs = [ "../README.md"; "../docs/undo-stack.md" ] in
  Alcotest.(check bool)
    "found the examples" true
    (List.length (List.concat_map ddf_commands docs) > 8);
  Alcotest.(check (list string))
    "every ddf line in a code block parses" []
    (List.concat_map unparsable_commands docs)

let import_line = "open! Import"

let modules_without_import () =
  ml_files ()
  |> List.filter (fun f -> not (String.equal f "import.ml"))
  |> List.filter (fun f ->
         let first =
           In_channel.with_open_bin
             (Filename.concat lib_dir f)
             In_channel.input_line
         in
         not (Option.equal String.equal first (Some import_line)))

let every_module_opens_import () =
  Alcotest.(check (list string))
    "start the module with open! Import, which shadows polymorphic compare" []
    (modules_without_import ())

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
          Alcotest.test_case "every module opens Import" `Quick
            every_module_opens_import;
        ] );
      ( "docs",
        [
          Alcotest.test_case "show only commands ddf accepts" `Quick
            docs_show_only_commands_ddf_accepts;
        ] );
      ( "help",
        [
          Alcotest.test_case "each flag means one thing in every command" `Quick
            each_flag_means_one_thing;
        ] );
    ]
