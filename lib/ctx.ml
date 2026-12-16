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
  cwd : string;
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
}

let command_line t =
  match t.argv with
  | [] -> "ddf"
  | _ :: args -> String.concat " " ("ddf" :: args)

let self_exe () =
  let exe = Sys.executable_name in
  if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe

let of_process () =
  let getenv name = Sys.getenv_opt name in
  {
    cwd = Unix.realpath (Sys.getcwd ());
    home = Option.value (getenv "HOME") ~default:"/";
    getenv;
    now = Unix.gettimeofday;
    stdin_tty = Unix.isatty Unix.stdin;
    stdout_tty = Unix.isatty Unix.stdout;
    read_line = (fun () -> In_channel.input_line stdin);
    out = print_endline;
    err = prerr_endline;
    self_exe = self_exe ();
    argv = Array.to_list Sys.argv;
  }
