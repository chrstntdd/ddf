(** Expiry of graveyard items. See the spec's GC section. *)

val retention : float
(** 3 days, in seconds. *)

val maybe_spawn : Ctx.t -> Store.t -> unit
(** When the store has no [Gc_ran] event in the last 24 hours, starts a detached
    [ctx.self_exe] with [DDF_GC=1] and [DDF_HOME] set to the store root and
    stdio on [/dev/null] and [/] as its working directory, and returns at once.
    Never raises. *)

val purge_items :
  Ctx.t ->
  Store.t ->
  Ledger.item list ->
  (Ledger.item * (unit, string) result) list
(** For each item: checks that [dest] lies inside the store's graveyard, renames
    [graveyard/<id>] to [graveyard/.purging/<id>], appends [Purged], then
    deletes the tree without following symlinks. *)

val run_expired : Ctx.t -> Store.t -> (int, string) result
(** One GC pass under an exclusive lock on [graveyard/.gc.lock]: finishes
    leftovers in [.purging/], purges items older than [retention], expires
    orphans by ctime, and appends [Gc_ran]. Returns the number of items purged.
    When another pass holds the lock, returns [Ok 0] at once. *)
