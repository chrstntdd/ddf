(** [ddf purge]. *)

val run :
  Ctx.t -> yes:bool -> anywhere:bool -> string list -> Ctx.Exit_code.outcome
(** Without targets, purges every restorable item under [ctx.cwd], or in the
    whole store when [anywhere]. Targets resolve over the whole store. *)
