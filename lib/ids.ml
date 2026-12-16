open! Import

type t = string

let is_hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false

let generate () =
  let bytes =
    In_channel.with_open_bin "/dev/urandom" (fun ic -> really_input_string ic 8)
  in
  String.concat ""
    (List.init 8 (fun i -> Printf.sprintf "%02x" (Char.code bytes.[i])))

let of_string s =
  if String.length s = 16 && String.for_all is_hex s then Some s else None

let to_string t = t
let equal = String.equal
let compare = String.compare

module Table = Hashtbl.Make (struct
  type nonrec t = t

  let equal = equal
  let hash = Hashtbl.hash
end)

let min_prefix = 4

let common_prefix_length a b =
  let n = min (String.length a) (String.length b) in
  let rec go i = if i < n && Char.equal a.[i] b.[i] then go (i + 1) else i in
  go 0

type 'a lookup = Unique of 'a | Ambiguous of 'a list | Missing

let find_prefix id_of values prefix =
  if String.length prefix < min_prefix || not (String.for_all is_hex prefix)
  then Missing
  else
    let matches =
      List.filter (fun v -> String.starts_with ~prefix (id_of v)) values
    in
    let distinct =
      List.fold_left
        (fun acc v ->
          if List.exists (fun w -> String.equal (id_of w) (id_of v)) acc then
            acc
          else v :: acc)
        [] matches
      |> List.rev
    in
    match distinct with [] -> Missing | [ v ] -> Unique v | vs -> Ambiguous vs

let prefix_for id ~longest_shared =
  String.sub id 0 (min (String.length id) (max min_prefix (longest_shared + 1)))

(* In sorted order, the ID that shares the longest prefix with [id] is one of
   its neighbours, so one sort gives every ID its short form. *)
let shortener all =
  let sorted = Array.of_list (List.sort_uniq String.compare all) in
  let n = Array.length sorted in
  let shorts = Table.create n in
  Array.iteri
    (fun i id ->
      let shared j =
        if j < 0 || j >= n then 0 else common_prefix_length id sorted.(j)
      in
      Table.replace shorts id
        (prefix_for id ~longest_shared:(max (shared (i - 1)) (shared (i + 1)))))
    sorted;
  fun id ->
    match Table.find_opt shorts id with
    | Some short -> short
    | None ->
        prefix_for id
          ~longest_shared:
            (Array.fold_left
               (fun acc other -> max acc (common_prefix_length id other))
               0 sorted)
