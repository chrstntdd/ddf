let rec rm_rf path =
  match Unix.lstat path with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()
  | { st_kind = S_DIR; _ } ->
      Sys.readdir path
      |> Array.iter (fun name -> rm_rf (Filename.concat path name));
      Unix.rmdir path
  | _ -> Unix.unlink path

let with_tmp_dir f =
  let dir =
    Filename.temp_dir ~temp_dir:(Filename.get_temp_dir_name ()) "ddf-test" ""
    |> Unix.realpath
  in
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> f dir)

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then (
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let write_file path contents =
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc -> output_string oc contents)

let read_file path = In_channel.with_open_bin path In_channel.input_all

let exists path =
  match Unix.lstat path with
  | _ -> true
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false

type io = { out : Buffer.t; err : Buffer.t }

let lines buf =
  match String.split_on_char '\n' (Buffer.contents buf) with
  | [] -> []
  | ls -> ( match List.rev ls with "" :: rest -> List.rev rest | _ -> ls)

let contains ~sub s =
  let n = String.length sub in
  let rec at i =
    i + n <= String.length s && (String.sub s i n = sub || at (i + 1))
  in
  at 0

let prose lines = String.concat " " (List.filter (( <> ) "") lines)
let headers lines = List.filter (String.starts_with ~prefix:"-- ") lines

let path s =
  match Ddf.Paths.of_string s with
  | Some p -> p
  | None -> invalid_arg ("not an absolute normalized path: " ^ s)

let ctx ?(env = []) ?(now = 1_700_000_000.) ?(stdin_tty = false)
    ?(stdout_tty = false) ?(input = []) ?(argv = [ "ddf" ])
    ?(self_exe = "/nonexistent/ddf") ~cwd ~home () =
  let io = { out = Buffer.create 256; err = Buffer.create 256 } in
  let pending = ref input in
  let read_line () =
    match !pending with
    | [] -> None
    | l :: rest ->
        pending := rest;
        Some l
  in
  let add buf line =
    Buffer.add_string buf line;
    Buffer.add_char buf '\n'
  in
  ( {
      Ddf.Ctx.cwd = path cwd;
      home;
      getenv = (fun k -> List.assoc_opt k env);
      now = (fun () -> now);
      stdin_tty;
      stdout_tty;
      read_line;
      out = add io.out;
      err = add io.err;
      self_exe;
      argv;
    },
    io )

let id_gen =
  let open QCheck2.Gen in
  let hex = "0123456789abcdef" in
  let* head = string_size ~gen:(oneof_list [ '0'; 'a' ]) (return 8) in
  let+ tail =
    string_size ~gen:(map (String.get hex) (int_bound 15)) (return 8)
  in
  Option.get (Ddf.Ids.of_string (head ^ tail))

let qcheck ?(count = 300) name gen ?print prop =
  QCheck_alcotest.to_alcotest (QCheck2.Test.make ~name ~count ?print gen prop)
