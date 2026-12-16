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

let short ~all id =
  let longest_shared =
    List.fold_left
      (fun acc other ->
        if String.equal other id then acc
        else max acc (common_prefix_length id other))
      0 all
  in
  String.sub id 0 (min (String.length id) (max min_prefix (longest_shared + 1)))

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
