(** Identifiers for operations and items. Both share one ID space. *)

type t = private string
(** 16 lowercase hex characters. *)

val generate : unit -> t
(** Reads 8 bytes from [/dev/urandom]. *)

val of_string : string -> t option
(** [Some id] when the string is exactly 16 lowercase hex characters. *)

val to_string : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int

module Table : Hashtbl.S with type key = t

val shortener : t list -> t -> string
(** [shortener all] sorts [all] once and returns a function that gives an ID's
    shortest prefix, at least 4 characters, that no other ID in [all] shares.
    Apply it to [all] once and reuse the result. *)

type 'a lookup = Unique of 'a | Ambiguous of 'a list | Missing

val find_prefix : ('a -> t) -> 'a list -> string -> 'a lookup
(** Finds the values whose ID starts with the given prefix. A prefix shorter
    than 4 characters, or one with characters outside [0-9a-f], is [Missing].
    Values that share an ID count once. *)
