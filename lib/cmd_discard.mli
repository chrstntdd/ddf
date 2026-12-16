(** [ddf [-f] <path>...]. See the spec's Commands section. *)

val run : Ctx.t -> force:bool -> string list -> Ctx.Exit_code.t
(** [force] skips the guard and nothing else. *)
