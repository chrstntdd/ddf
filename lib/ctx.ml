open! Import

module Exit_code = struct
  type t = [ `Ok | `Failed | `Usage ]
  type outcome = [ `Ok | `Failed ]

  let to_int : [< t ] -> int = function `Ok -> 0 | `Failed -> 1 | `Usage -> 2

  let doc : t -> string = function
    | `Ok -> "on success, or when there was nothing to do."
    | `Failed ->
        "when an item failed, or ddf refused: a protected path, or a purge \
         that was not confirmed."
    | `Usage -> "on a usage error."
end

type t = {
  cwd : Paths.t;
  home : string;
  getenv : string -> string option;
  now : unit -> float;
  stdin_tty : bool;
  stdout_tty : bool;
  read_line : unit -> string option;
  out : string -> unit;
  err : string -> unit;
  self_exe : string;
  argv : string list;
  op_id : Ids.t;
}

let command_line t =
  match t.argv with
  | [] -> "ddf"
  | _ :: args -> String.concat " " ("ddf" :: args)

let self_exe ~cwd =
  let exe = Sys.executable_name in
  if Filename.is_relative exe then Filename.concat (Paths.to_string cwd) exe
  else exe

type startup_error = No_working_directory of string | Home_not_set

let working_directory () =
  match Paths.realpath (Sys.getcwd ()) with
  | cwd -> Ok cwd
  | exception Sys_error message -> Error (No_working_directory message)
  | exception Unix.Unix_error (e, _, _) ->
      Error (No_working_directory (Unix.error_message e))

let home getenv =
  match getenv "HOME" with
  | None | Some "" -> Error Home_not_set
  | Some home -> Ok home

let of_process () =
  let ( let* ) = Result.bind in
  let getenv name = Sys.getenv_opt name in
  let* cwd = working_directory () in
  let* home = home getenv in
  Ok
    {
      cwd;
      home;
      getenv;
      now = Unix.gettimeofday;
      stdin_tty = Unix.isatty Unix.stdin;
      stdout_tty = Unix.isatty Unix.stdout;
      read_line = (fun () -> In_channel.input_line stdin);
      out = print_endline;
      err = prerr_endline;
      self_exe = self_exe ~cwd;
      argv = Array.to_list Sys.argv;
      op_id = Ids.generate ();
    }
