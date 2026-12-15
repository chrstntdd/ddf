let minute = 60.
let hour = 60. *. minute
let day = 24. *. hour
let whole unit_ seconds = int_of_float (seconds /. unit_)

let ago ~now at =
  let elapsed = now -. at in
  if elapsed < minute then "just now"
  else if elapsed < hour then Printf.sprintf "%dm ago" (whole minute elapsed)
  else if elapsed < day then Printf.sprintf "%dh ago" (whole hour elapsed)
  else Printf.sprintf "%dd ago" (whole day elapsed)

type expiry = Expired | Remaining of string

let expiry ~now ~expires_at =
  let left = expires_at -. now in
  if left <= 0. then Expired
  else if left < minute then Remaining "<1m"
  else if left < hour then Remaining (Printf.sprintf "%dm" (whole minute left))
  else if left < day then
    Remaining
      (Printf.sprintf "%dh %dm" (whole hour left)
         (whole minute (Float.rem left hour)))
  else
    Remaining
      (Printf.sprintf "%dd %dh" (whole day left)
         (whole hour (Float.rem left day)))

let expires_in ~now ~expires_at =
  match expiry ~now ~expires_at with Expired -> "expired" | Remaining r -> r

let status_word : Ledger.status -> string = function
  | Restorable -> "restorable"
  | Restored -> "restored"
  | Expired -> "expired"
  | Purged -> "purged"

let list ~now ~cwd ~retention ~all ~is_dir (ops : Ledger.op list) =
  let ids =
    List.concat_map
      (fun (op : Ledger.op) ->
        op.op_id :: List.map (fun (i : Ledger.item) -> i.item_id) op.items)
      ops
  in
  let short id = Ids.short ~all:ids id in
  let header (op : Ledger.op) =
    let expiry =
      match expiry ~now ~expires_at:(op.discarded_at +. retention) with
      | Expired -> "expired"
      | Remaining left -> "expires in " ^ left
    in
    String.concat " · "
      [ "op " ^ short op.op_id; ago ~now op.discarded_at; expiry; op.argv ]
  in
  let item_line (item : Ledger.item) =
    let slash = if is_dir item.dest then "/" else "" in
    let status = if all then "  " ^ status_word item.status else "" in
    Printf.sprintf "  %s  %s%s%s" (short item.item_id)
      (Paths.display ~cwd item.src)
      slash status
  in
  let shown (op : Ledger.op) =
    if all then op.items
    else
      List.filter
        (fun (i : Ledger.item) -> i.status = Ledger.Restorable)
        op.items
  in
  List.concat_map
    (fun op ->
      match shown op with
      | [] -> []
      | items -> header op :: List.map item_line items)
    ops
