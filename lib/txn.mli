(** Transaction scopes over a statement runner, so the cleanup rules live in one
    place and can be tested without a database. Whatever fails (the body, the
    commit, or the cleanup itself), a scope never returns with the connection
    still inside it. *)

type 'e exec = string -> (unit, 'e) result
(** Runs one SQL statement. *)

val savepoint :
  'e exec -> string -> (unit -> ('a, 'e) result) -> ('a, 'e) result
(** [savepoint exec name f] runs [f] inside [SAVEPOINT name] and releases it
    when [f] returns [Ok]. When [f] returns [Error] or raises, or the release
    fails, it rolls back to the savepoint and releases it, which leaves an
    enclosing transaction open. If that release fails too, it ends the whole
    transaction with [ROLLBACK]. *)

val immediate : 'e exec -> (unit -> ('a, 'e) result) -> ('a, 'e) result
(** Runs [f] between [BEGIN IMMEDIATE] and [COMMIT]. Rolls back when [f] returns
    [Error] or raises, or the commit fails. *)
