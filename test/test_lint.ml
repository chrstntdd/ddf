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

let () =
  Alcotest.run "Lint"
    [
      ( "lib",
        [
          Alcotest.test_case "no ddf command or flag is typed by hand" `Quick
            no_hand_typed_commands;
        ] );
    ]
