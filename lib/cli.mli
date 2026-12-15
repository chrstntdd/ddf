(** Command-line parsing and dispatch. *)

type command =
  | Discard of { interactive : bool; yolo : bool; paths : string list }
  | Undo of { anywhere : bool; target : string option }
  | Restore of { targets : string list }
  | List of { anywhere : bool; all : bool }
  | Purge of {
      yes : bool;
      expired_only : bool;
      quiet : bool;
      targets : string list;
    }

val parse : string array -> (command, int) result
(** Parses a full [argv], program name first. Subcommand names match exactly:
    [ddf pur] is [Discard] of ["pur"]. [Error code] when parsing ends without a
    command (help, version, or a usage error), with the exit code to use; the
    message is already printed. *)

val dispatch : Ctx.t -> command -> Ctx.Exit_code.t
val main : Ctx.t -> string array -> int
