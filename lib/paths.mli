type t
(** An absolute path with no trailing slash and no empty, ["."] or [".."]
    component, so one directory has one spelling and [is_under] can compare by
    prefix. *)

val of_string : string -> t option
val to_string : t -> string
val root : t
val equal : t -> t -> bool

val realpath : string -> t
(** [Unix.realpath]. Raises [Unix.Unix_error]. *)

val child : t -> string -> t
(** [child dir name] is [dir/name]. [name] must be one component; anything else
    raises [Invalid_argument]. *)

val parent : t -> t
(** The parent of [root] is [root]. *)

val with_suffix : t -> string -> t
(** [with_suffix path ".bak"] is [path.bak]. Raises [Invalid_argument] for
    [root] or a suffix with a ['/']. *)

val strip_trailing_slashes : string -> string
(** ["a/b//"] becomes ["a/b"]. ["/"] stays ["/"]. *)

val resolve_src : cwd:t -> string -> (t, Unix.error) result
(** Resolves a user argument to [realpath(parent) / basename], after stripping
    trailing slashes. The last component is not resolved, so a symlink stays the
    link itself. An argument whose last component is ["."] or [".."] is fully
    resolved. [Error] when the parent does not exist. The target itself need not
    exist. *)

val resolve_lenient : cwd:t -> string -> t
(** Like [resolve_src], but a missing parent is not an error: the deepest
    existing ancestor is resolved with [realpath] and the missing components are
    appended, with ["."] and [".."] applied lexically. Used to name a path that
    may no longer exist, such as a restore target whose parents were discarded.
*)

val is_under : root:t -> t -> bool
(** [true] when the path equals [root] or lies inside it. *)

val display : cwd:t -> t -> string
(** Relative to [cwd] when the path is under it (["."] for [cwd] itself),
    absolute otherwise. *)

val drop_covered : ('a -> t) -> 'a list -> 'a list * ('a * 'a) list
(** [drop_covered path_of values] keeps each value whose path is neither inside
    the path of another value nor equal to an earlier one, in their original
    order. Each dropped value is paired with a value that covers it: one whose
    path is an ancestor, or the first with the same path. Expected time O(n *
    depth). *)
