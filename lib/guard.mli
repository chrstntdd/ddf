(** Paths ddf refuses to discard without [-y]. See the spec's Guard table. *)

type reason =
  | Root
  | Home
  | Cwd_or_ancestor
  | Home_toplevel
  | Git_root
  | Store_dir

val check :
  home:string -> cwd:string -> store:Store.t -> string -> reason option
(** [path] is already resolved by [Paths.resolve_src]; [cwd] is a realpath.
    Probes the filesystem for a [.git] entry. Returns the first matching reason
    in the order of the type. *)

val describe : reason -> string
(** The reason text from the spec, for example ["it is a git repository root"].
*)
