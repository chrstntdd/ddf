(** [ddf undo] and [ddf restore]. See the spec's Restore rules. *)

val undo : Ctx.t -> anywhere:bool -> string option -> Ctx.Exit_code.t
val restore : Ctx.t -> string list -> Ctx.Exit_code.t
