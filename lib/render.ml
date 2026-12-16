open! Import

let minute = 60.
let hour = 60. *. minute
let day = 24. *. hour
let whole unit_ seconds = int_of_float (seconds /. unit_)

let ago ~now at =
  let elapsed = now -. at in
  if Float.O.(elapsed < minute) then "just now"
  else if Float.O.(elapsed < hour) then
    Printf.sprintf "%dm ago" (whole minute elapsed)
  else if Float.O.(elapsed < day) then
    Printf.sprintf "%dh ago" (whole hour elapsed)
  else Printf.sprintf "%dd ago" (whole day elapsed)

type expiry = Expired | Remaining of string

let expiry ~now ~expires_at =
  let left = expires_at -. now in
  if Float.O.(left <= 0.) then Expired
  else if Float.O.(left < minute) then Remaining "<1m"
  else if Float.O.(left < hour) then
    Remaining (Printf.sprintf "%dm" (whole minute left))
  else if Float.O.(left < day) then
    Remaining
      (Printf.sprintf "%dh %dm" (whole hour left)
         (whole minute (Float.rem left hour)))
  else
    Remaining
      (Printf.sprintf "%dd %dh" (whole day left)
         (whole hour (Float.rem left day)))

let expires_in ~now ~expires_at =
  match expiry ~now ~expires_at with Expired -> "expired" | Remaining r -> r

let list ~now ~cwd ~retention ~short ~is_dir (ops : Ledger.op list) =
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
    Printf.sprintf "  %s  %s%s" (short item.item_id)
      (Paths.display ~cwd item.src)
      slash
  in
  List.concat_map
    (fun (op : Ledger.op) -> header op :: List.map item_line op.items)
    ops
