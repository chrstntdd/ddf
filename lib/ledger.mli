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
}

val is_restorable : item -> bool

type op = {
  op_id : Ids.t;
  argv : string;
  discarded_at : float;
  items : item list;  (** in discard order *)
}

val project : Events.t list -> item list
(** Pure. One item per [Discarded] event, with the status of the item's latest
    event. [Discard_failed] never creates an item. Newest first by
    [discarded_at], ties broken by [seq]. *)

type view
(** Every item of one store, of any status. Commands read items out of a view
    only through a [scope], so none acts on the whole store by accident. *)

type scope =
  | Under of string  (** items whose [src] is this directory or inside it *)
  | Everywhere

val load : Ctx.t -> Store.t -> view
(** Reads the store and projects it. For each [Restorable] item whose [dest] no
    longer exists (checked with [lstat]), appends one [Observed_expired] event
    and keeps the item as [Expired]. A store that cannot be opened gives an
    empty view and one note through [ctx.err]. A store whose database file does
    not exist yet gives an empty view silently. *)

val of_events : Events.t list -> view
(** [project], as a view. Pure. *)

val restorable : scope -> view -> item list
(** The [Restorable] items in [scope], newest first. *)

val find : view -> Ids.t -> item option
(** The item with this exact ID, of any status. *)

val dedupe : item list -> item list
(** Keeps the first item of each [item_id], in order. *)

val group_by_op : item list -> op list
(** Groups items by [op_id], ops in the order their first item appears and items
    in input order. Each op has at least one item, and its [discarded_at] is the
    earliest of its items. *)

val ops : item list -> op list
(** For items newest first, as [project] and [restorable] give them: groups them
    by op, newest op first, each op's items in discard order. *)

val short : view -> Ids.t -> string
(** [Ids.shortener] over every op and item ID in the view. Apply it to the view
    once and reuse the result. *)

type target = Op of op | Item of item

val resolve_target : cwd:string -> view -> string -> target Ids.lookup
(** First tries the argument as an ID prefix over ops and items of any status.
    An op and an item never share an ID, so a prefix matching both kinds is
    [Ambiguous]. An argument that contains [/], or is [.] or [..], is never an
    ID prefix, so [./cafe] names the path [cafe]. When no ID matches, resolves
    the argument with [Paths.resolve_lenient] and returns the newest
    [Restorable] item whose [src] equals it. *)

val next_undo : scope -> view -> op option
(** The newest op with a [Restorable] item in [scope]. The returned op contains
    all its [Restorable] items, in scope or not. *)
