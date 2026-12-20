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
      op_id = Ddf.Ids.generate ();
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

let seed =
  match Sys.getenv_opt "QCHECK_SEED" with
  | Some s -> int_of_string s
  | None ->
      Random.self_init ();
      Random.int 1_000_000_000

let qcheck ?(count = 300) name gen ?print prop =
  QCheck_alcotest.to_alcotest
    ~rand:(Random.State.make [| seed |])
    (QCheck2.Test.make ~name ~count ?print gen prop)

let with_output_to fd f =
  let saved_out = Unix.dup Unix.stdout and saved_err = Unix.dup Unix.stderr in
  Unix.dup2 fd Unix.stdout;
  Unix.dup2 fd Unix.stderr;
  Fun.protect f ~finally:(fun () ->
      Format.pp_print_flush Format.std_formatter ();
      Format.pp_print_flush Format.err_formatter ();
      flush_all ();
      Unix.dup2 saved_out Unix.stdout;
      Unix.dup2 saved_err Unix.stderr;
      Unix.close saved_out;
      Unix.close saved_err)

let run name suites =
  let log = Filename.temp_file "ddf-alcotest" ".log" in
  let passed =
    let fd = Unix.openfile log [ O_WRONLY; O_TRUNC ] 0o600 in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        with_output_to fd (fun () ->
            match Alcotest.run ~and_exit:false name suites with
            | () -> true
            | exception Alcotest.Test_error -> false))
  in
  let output = read_file log in
  Sys.remove log;
  if not passed then (
    print_string output;
    Printf.printf "Rerun with QCHECK_SEED=%d to replay the property tests.\n"
      seed;
    exit 1)

type tree =
  | File of string * string
  | Dir of string * tree list
  | Link of string * string

let rec build dir trees =
  List.iter
    (function
      | File (name, contents) -> write_file (Filename.concat dir name) contents
      | Dir (name, kids) ->
          let path = Filename.concat dir name in
          Unix.mkdir path 0o755;
          build path kids
      | Link (name, target) -> Unix.symlink target (Filename.concat dir name))
    trees

let snapshot root =
  let rec walk rel acc =
    let path = if rel = "" then root else Filename.concat root rel in
    Sys.readdir path |> Array.to_list
    |> List.fold_left
         (fun acc name ->
           let rel = if rel = "" then name else Filename.concat rel name in
           let full = Filename.concat root rel in
           match (Unix.lstat full).st_kind with
           | S_DIR -> walk rel (("d " ^ rel) :: acc)
           | S_LNK ->
               Printf.sprintf "l %s -> %s" rel (Unix.readlink full) :: acc
           | _ -> Printf.sprintf "f %s = %s" rel (read_file full) :: acc)
         acc
  in
  List.sort String.compare (walk "" [])

let rec pp_tree trees =
  String.concat " "
    (List.map
       (function
         | File (n, _) -> n
         | Link (n, t) -> n ^ "->" ^ t
         | Dir (n, kids) -> Printf.sprintf "%s/[%s]" n (pp_tree kids))
       trees)
