(** [ddf [-i] [-y] <path>...]. See the spec's Commands section. *)

val run :
  Ctx.t -> interactive:bool -> yolo:bool -> string list -> Ctx.Exit_code.t
