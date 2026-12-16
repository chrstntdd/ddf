(** Command-line parsing and dispatch. *)

val parse : string array -> (Command.t, Ctx.Exit_code.t) result
(** Parses a full [argv], program name first. Subcommand names match exactly:
    [ddf pur] is [Discard] of ["pur"]. [Error code] when parsing ends without a
    command (help, version, or a usage error), with the exit code to use; the
    message is already printed. *)

val dispatch : Ctx.t -> Command.t -> Ctx.Exit_code.outcome

val main : Ctx.t -> string array -> int
(** With [DDF_GC=1] in the environment, runs one silent GC pass over the store
    and ignores [argv]. This is how [Gc.maybe_spawn] starts the background GC.
*)
