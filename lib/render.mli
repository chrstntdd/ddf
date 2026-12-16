(** Pure text formatting for command output. *)

val ago : now:float -> float -> string
(** ["just now"] under a minute, then ["4m ago"], ["2h ago"], ["3d ago"]. *)

val expires_in : now:float -> expires_at:float -> string
(** ["2d 23h"], ["5h 10m"], ["12m"], ["<1m"], or ["expired"] when past. *)

val list :
  now:float ->
  cwd:string ->
  retention:float ->
  short:(Ids.t -> string) ->
  is_dir:(string -> bool) ->
  Ledger.op list ->
  string list
(** The lines of [ddf list], in the format of the spec. [short] shows an ID;
    pass [Ledger.short] so a shown prefix is unique among every ID a target can
    match. [is_dir] is called with an item's [dest] to decide the trailing [/].
    Every item of every op appears; the caller picks them with
    [Ledger.restorable]. *)
