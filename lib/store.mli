(** Where the log and graveyard live. See the spec's Stores section. *)

type kind = Env  (** from [$DDF_HOME] *) | Global

type t = private {
  kind : kind;
  root : string;
      (** Canonical: two spellings of one directory give the same [root]. *)
  db : string;  (** [root/ddf.db] *)
  graveyard : string;  (** [root/graveyard] *)
}

val of_root : kind -> string -> t
(** Builds the record from an absolute root path, canonicalized with [realpath]
    (or [Paths.resolve_lenient] when the root does not exist yet). Creates
    nothing. *)

val global_root : Ctx.t -> string
(** [$XDG_DATA_HOME/ddf] when set, else [~/Library/Application Support/ddf] on
    macOS and [~/.local/share/ddf] elsewhere. *)

val resolve : Ctx.t -> t
(** [$DDF_HOME], resolved against [ctx.cwd] when relative, else the global
    store. Touches nothing on disk. *)

val ensure : t -> (unit, Report.t) result
(** Creates [root] and [graveyard] when missing, and checks that [graveyard] is
    writable. The [Error] report names the root and suggests [DDF_HOME]. *)

val label : t -> string option
(** [None] for the global store; otherwise the [$DDF_HOME] root. Relative
    display is the caller's job. *)
