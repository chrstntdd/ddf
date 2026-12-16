(** Effects a command may use. Commands never read the process environment
    directly, so tests build a [t] with fake values. *)

module Exit_code : sig
  type t = [ `Ok | `Failed | `Usage ]

  type outcome = [ `Ok | `Failed ]
  (** What a command returns. [`Usage] comes only from argument parsing. *)

  val to_int : [< t ] -> int
  (** [`Ok] is 0, [`Failed] is 1, [`Usage] is 2. *)

  val doc : t -> string
  (** When ddf exits with this code, as [--help] shows it. *)
end

type t = {
  cwd : string;  (** [realpath] of the working directory *)
  home : string;
  getenv : string -> string option;
  now : unit -> float;  (** unix seconds *)
  stdin_tty : bool;
  stdout_tty : bool;
  read_line : unit -> string option;
  out : string -> unit;  (** writes one line to stdout *)
  err : string -> unit;  (** writes one line to stderr *)
  self_exe : string;  (** absolute path of the running ddf binary *)
  argv : string list;  (** the full command line, program name first *)
}

val command_line : t -> string
(** [argv] joined with spaces, with the program name shown as [ddf]. *)

val of_process : unit -> t
