(** Command-line parsing and dispatch. *)

val parse : string array -> (Command.t, Ctx.Exit_code.t) result
(** Parses a full [argv], program name first. Subcommand names match exactly:
    [ddf pur] is [Discard] of ["pur"]. [Error code] when parsing ends without a
    command (help, version, or a usage error), with the exit code to use; the
    message is already printed. *)

val dispatch : Ctx.t -> Command.t -> Ctx.Exit_code.outcome

val main : Ctx.t -> string array -> int
(** With [DDF_GC=1] in the environment and no arguments after the program name,
    runs one silent GC pass over the store. This is how [Gc.maybe_spawn] starts
    the background GC. With arguments, [DDF_GC] is ignored. *)

val run_process : unit -> int
(** [main] over the real process. When the process gives no usable working
    directory or [HOME], prints a report and returns 1. *)
