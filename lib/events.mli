type kind =
  | Discarded
  | Discard_failed
  | Restored
  | Restore_failed
  | Purged
  | Observed_expired
  | Gc_ran

val kind_to_string : kind -> string
(** The value stored in the [kind] column, such as ["discard_failed"]. *)

val kind_of_string : string -> kind option

val all_kinds : kind list
(** Every kind, once. *)

type draft = {
  ts : float;
  op_id : Ids.t;
  item_id : Ids.t option;
  kind : kind;
  src : string option;
  dest : string option;
  cwd : string;
  argv : string;
  detail : string option;
}

val make :
  Ctx.t ->
  op_id:Ids.t ->
  ?item_id:Ids.t ->
  ?src:string ->
  ?dest:string ->
  ?detail:string ->
  kind ->
  draft
(** A draft stamped with the context's clock, working directory and command
    line. *)

type t = { seq : int; event : draft }
(** A stored event. [seq] gives the total order. *)

type db

val open_db : string -> (db, string) result
(** Opens or creates the database file. Turns on WAL mode, sets [busy_timeout]
    to 5000 ms, creates the schema when missing, migrates a version 1 log, and
    sets [user_version] to 2. [Error] for a log whose [user_version] is newer
    than this ddf reads; such a log is left untouched. The parent directory must
    exist. *)

val close : db -> unit

val with_db : string -> (db -> 'a) -> ('a, string) result
(** Opens the database, runs the function, and closes the database, also when
    the function raises. Every function in this module reports failure through
    its [result], so a callback built from them never raises. *)

val append : db -> draft -> (unit, string) result
(** Stores the draft's [cwd] and [argv] once per op: the op's first event
    records them, and later events of the op keep the first values. *)

val append_if_latest :
  db ->
  item_id:Ids.t ->
  latest_seq:int ->
  draft ->
  ([ `Appended | `Superseded ], string) result
(** Appends the draft for [item_id] only while [latest_seq] is still the newest
    [seq] among that item's events. [`Superseded] when another event for the
    item was written since, and nothing is appended. *)

val all : db -> (t list, string) result
(** Every event, ordered by [seq]. A row this ddf cannot parse is skipped. *)

val last_gc : db -> (float option, string) result
(** The [ts] of the newest [Gc_ran] event. *)

val read : string -> (t list, string) result
(** [all] over a database file, opened and closed around the read. *)
