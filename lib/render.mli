(** Pure text formatting for command output. *)

val ago : now:float -> float -> string
(** ["just now"] under a minute, then ["4m ago"], ["2h ago"], ["3d ago"]. *)

val expires_in : now:float -> expires_at:float -> string
(** ["2d 23h"], ["5h 10m"], ["12m"], ["<1m"], or ["expired"] when past. *)

val list :
  now:float ->
  cwd:string ->
  retention:float ->
  all:bool ->
  is_dir:(string -> bool) ->
  Ledger.op list ->
  string list
(** The lines of [ddf list], in the format of the spec. Short IDs are computed
    over every op and item ID in the input. [is_dir] is called with an item's
    [dest] to decide the trailing [/]. Without [all], only [Restorable] items
    appear, and ops with none are dropped. With [all], every item appears with
    its status after the path. *)
