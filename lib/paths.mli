(** Path rules from the spec's Paths section. All paths are plain strings. *)

val strip_trailing_slashes : string -> string
(** ["a/b//"] becomes ["a/b"]. ["/"] stays ["/"]. *)

val resolve_src : cwd:string -> string -> (string, string) result
(** Resolves a user argument to [realpath(parent) / basename], after stripping
    trailing slashes. The last component is not resolved, so a symlink stays the
    link itself. An argument whose last component is ["."] or [".."] is fully
    resolved. [Error] when the parent does not exist; the message is the system
    error text. The target itself need not exist. *)

val resolve_lenient : cwd:string -> string -> string
(** Like [resolve_src], but a missing parent is not an error: the deepest
    existing ancestor is resolved with [realpath] and the missing components are
    appended as given. Used to name a path that may no longer exist, such as a
    restore target whose parents were discarded. *)

val is_under : root:string -> string -> bool
(** [true] when the path equals [root] or lies inside it. Both must be absolute
    and normalized. *)

val display : cwd:string -> string -> string
(** Relative to [cwd] when the path is under it (["."] for [cwd] itself),
    absolute otherwise. *)
