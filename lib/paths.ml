open! Import

type t = string

let to_string t = t
let root = "/"
let equal = String.equal
let is_component c = not (List.mem ~equal:String.equal c [ ""; "."; ".." ])

let of_string s =
  match String.split_on_char '/' s with
  | [ ""; "" ] -> Some s
  | "" :: (_ :: _ as parts) when List.for_all is_component parts -> Some s
  | _ -> None

let realpath path = Unix.realpath path

let child t name =
  if is_component name && not (String.contains name '/') then
    Filename.concat t name
  else invalid_arg ("Paths.child: " ^ name)

let parent t = Filename.dirname t

let with_suffix t suffix =
  if String.equal t root || String.contains suffix '/' then
    invalid_arg ("Paths.with_suffix: " ^ suffix)
  else t ^ suffix

let strip_trailing_slashes s =
  let rec last i = if i > 0 && Char.equal s.[i] '/' then last (i - 1) else i in
  if String.equal s "" then s
  else String.sub s 0 (last (String.length s - 1) + 1)

let absolute ~cwd arg =
  let arg = strip_trailing_slashes arg in
  if Filename.is_relative arg then Filename.concat cwd arg else arg

let resolve_src ~cwd arg =
  let abs = absolute ~cwd arg in
  let base = Filename.basename abs in
  try
    if String.equal base "." || String.equal base ".." || String.equal abs "/"
    then Ok (Unix.realpath abs)
    else Ok (Filename.concat (Unix.realpath (Filename.dirname abs)) base)
  with Unix.Unix_error (e, _, _) -> Error e

let append dir = function
  | "" | "." -> dir
  | ".." -> Filename.dirname dir
  | name -> Filename.concat dir name

let resolve_lenient ~cwd arg =
  match resolve_src ~cwd arg with
  | Ok path -> path
  | Error _ ->
      let rec go dir missing =
        match Unix.realpath dir with
        | real -> List.fold_left append real missing
        | exception Unix.Unix_error _ ->
            let parent = Filename.dirname dir in
            if String.equal parent dir then List.fold_left append "/" missing
            else go parent (Filename.basename dir :: missing)
      in
      go (absolute ~cwd arg) []

let is_under ~root path =
  String.equal path root || String.equal root "/"
  || String.starts_with ~prefix:(root ^ "/") path

let display ~cwd path =
  if String.equal path cwd then "."
  else if String.equal cwd "/" then String.sub path 1 (String.length path - 1)
  else if is_under ~root:cwd path then
    String.sub path
      (String.length cwd + 1)
      (String.length path - String.length cwd - 1)
  else path

module Table = Hashtbl.Make (String)

(* Indexes the first value of each path, then walks every path's ancestors up
   to the root looking for another value. Expected O(n * depth), and no sort:
   a sort on raw strings would put a/b-c between a/b and a/b/c. *)
let drop_covered path_of values =
  let indexed = List.mapi (fun i v -> (i, v)) values in
  let first = Table.create (List.length values) in
  List.iter
    (fun (i, v) ->
      let p = path_of v in
      if not (Table.mem first p) then Table.replace first p (i, v))
    indexed;
  let rec ancestor_in_batch p =
    let up = parent p in
    if String.equal up p then None
    else
      match Table.find_opt first up with
      | Some (_, v) -> Some v
      | None -> ancestor_in_batch up
  in
  let kept, dropped =
    List.fold_left
      (fun (kept, dropped) (i, v) ->
        let p = path_of v in
        match ancestor_in_batch p with
        | Some by -> (kept, (v, by) :: dropped)
        | None -> (
            match Table.find_opt first p with
            | Some (j, by) when j <> i -> (kept, (v, by) :: dropped)
            | _ -> (v :: kept, dropped)))
      ([], []) indexed
  in
  (List.rev kept, List.rev dropped)
