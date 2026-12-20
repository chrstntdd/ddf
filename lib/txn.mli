(** Transaction scopes over a statement runner, so the cleanup rules live in one
    place and can be tested without a database. *)

type exec = string -> (unit, string) result
(** Runs one SQL statement. *)

val savepoint :
  exec -> string -> (unit -> ('a, string) result) -> ('a, string) result
(** [savepoint exec name f] runs [f] inside [SAVEPOINT name] and releases it
    when [f] returns [Ok]. *)

val immediate : exec -> (unit -> ('a, string) result) -> ('a, string) result
(** Runs [f] between [BEGIN IMMEDIATE] and [COMMIT]. *)
