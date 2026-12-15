(** [ddf purge]. *)

val run :
  Ctx.t ->
  yes:bool ->
  expired_only:bool ->
  quiet:bool ->
  string list ->
  Ctx.Exit_code.t
