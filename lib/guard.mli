type reason =
  | Root
  | Home
  | Cwd_or_ancestor
  | Home_toplevel
  | Git_root
  | Store_dir

val check :
  home:string -> cwd:Paths.t -> store:Store.t -> Paths.t -> reason option
(** Probes the filesystem for a [.git] entry. Returns the first matching reason
    in the order of the type. *)

val describe : reason -> string
