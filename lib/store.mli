(** Where the log and graveyard live. See the spec's Stores section. *)

type kind =
  | Env  (** from [$DDF_HOME] *)
  | Local  (** a [.ddf/] directory *)
  | Global

type t = {
  kind : kind;
  root : string;
  db : string;  (** [root/ddf.db] *)
  graveyard : string;  (** [root/graveyard] *)
}

val of_root : kind -> string -> t
(** Builds the record from a root path. Touches nothing on disk. *)

val global_root : Ctx.t -> string
(** [$XDG_DATA_HOME/ddf] when set, else [~/Library/Application Support/ddf] on
    macOS and [~/.local/share/ddf] elsewhere. *)

val find_local : Ctx.t -> t option
(** The nearest [.ddf/] directory from [ctx.cwd] upward. The walk stops at a
    filesystem boundary (a change of [st_dev]) and at [/]. *)

val resolve : Ctx.t -> t
(** The store for writes: [$DDF_HOME], else [find_local], else the global store.
    Touches nothing on disk except [stat] calls. *)

val readable : Ctx.t -> t list
(** The stores to read from: only the [$DDF_HOME] store when it is set,
    otherwise the local store (when one exists) followed by the global store. No
    duplicates. *)

val ensure : t -> (unit, string) result
(** Creates [root] and [graveyard] when missing. For a [Local] store, also
    writes [root/.gitignore] containing ["*\n"] when it is missing. Checks that
    [graveyard] is writable. The [Error] message is the full user-facing text
    from the spec, including the [DDF_HOME] hint line. *)

val label : t -> string option
(** [None] for the global store; otherwise the root as shown in output, for
    example [".ddf"] or the [$DDF_HOME] path. Relative display is the caller's
    job. *)
