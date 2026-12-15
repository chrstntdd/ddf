(** Item state derived from the event logs. See the spec's Derived item status
    and Identifiers sections. *)

type status = Restorable | Restored | Expired | Purged

type item = {
  item_id : Ids.t;
  op_id : Ids.t;
  src : string;
  dest : string;
  discarded_at : float;
  argv : string;  (** command line of the discard *)
  status : status;
  store : Store.t;
}

type op = {
  op_id : Ids.t;
  argv : string;
  discarded_at : float;
  store : Store.t;
  items : item list;  (** in discard order *)
}

val project : Store.t -> Events.t list -> item list
(** Pure. One item per [Discarded] event, with the status of the item's latest
    event. [Discard_failed] never creates an item. Newest first by
    [discarded_at], ties broken by [seq]. *)

val load : Ctx.t -> Store.t list -> item list
(** Reads every store, projects, and merges newest first. For each [Restorable]
    item whose [dest] no longer exists (checked with [lstat]), appends one
    [Observed_expired] event to that item's store and returns the item as
    [Expired]. A store that cannot be opened is skipped with one note through
    [ctx.err]. A store whose database file does not exist yet is skipped
    silently. *)

val ops : item list -> op list
(** Groups items by [op_id]. Newest op first. *)

val in_scope : cwd:string -> item -> bool
(** [Paths.is_under ~root:cwd item.src]. *)

type target = Op of op | Item of item

val resolve_target : cwd:string -> item list -> string -> target Ids.lookup
(** First tries the argument as an ID prefix over ops and items of any status.
    An op and an item never share an ID, so a prefix matching both kinds is
    [Ambiguous]. When no ID matches, resolves the argument with
    [Paths.resolve_lenient] and returns the newest [Restorable] item whose [src]
    equals it. *)

val next_undo : cwd:string -> anywhere:bool -> item list -> op option
(** The newest op with at least one [Restorable] item; unless [anywhere], the
    item must also be [in_scope]. The returned op contains only its [Restorable]
    items. *)
