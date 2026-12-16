(** [ddf undo]. See the spec's Restore rules. *)

val run : Ctx.t -> string list -> Ctx.Exit_code.outcome
(** Without targets, restores the newest operation that has a restorable item.
    With targets, restores each one, and prints one summary line per operation.
*)
