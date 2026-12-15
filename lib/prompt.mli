val is_confirm_line : string -> bool
(** [true] for ["y"], ["Y"], ["yes"] and ["YES"], ignoring surrounding
    whitespace. *)

val confirm : Ctx.t -> string -> bool
(** Asks a y/N question on stderr and reads one line. Returns [false] without
    asking when stdin is not a TTY, and on end of input. *)
