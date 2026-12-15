(** Paths ddf refuses to discard without [-y]. See the spec's Guard table. *)

type reason =
  | Root
  | Home
  | Cwd_or_ancestor
  | Home_toplevel
  | Git_root
  | Store_dir
  | Contains_store

val check :
  home:string -> cwd:string -> stores:Store.t list -> string -> reason option
(** [path] is already resolved by [Paths.resolve_src]; [cwd] is a realpath.
    Probes the filesystem for [.git] and [.ddf] entries. [stores] are the stores
    whose roots are protected. Returns the first matching reason in the order of
    the type. *)

val describe : reason -> string
(** The reason text from the spec, for example ["it is a git repository root"].
*)
