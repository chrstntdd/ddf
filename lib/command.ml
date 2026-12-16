open! Import

type t =
  | Discard of { force : bool; paths : string list }
  | Undo of { targets : string list }
  | List of { anywhere : bool }
  | Purge of { yes : bool; anywhere : bool; targets : string list }

let subcommands = [ "undo"; "list"; "purge" ]
let flag on word = if on then [ word ] else []
let looks_like_flag arg = String.starts_with ~prefix:"-" arg

let positionals ?(reserved = []) args =
  let first_reserved =
    match args with
    | first :: _ -> List.mem ~equal:String.equal first reserved
    | [] -> false
  in
  flag (first_reserved || List.exists looks_like_flag args) "--" @ args

let render = function
  | Discard { force; paths } ->
      ("ddf" :: flag force "-f") @ positionals ~reserved:subcommands paths
  | Undo { targets } -> [ "ddf"; "undo" ] @ positionals targets
  | List { anywhere } -> [ "ddf"; "list" ] @ flag anywhere "--anywhere"
  | Purge { yes; anywhere; targets } ->
      [ "ddf"; "purge" ] @ flag yes "-y" @ flag anywhere "--anywhere"
      @ positionals targets

let is_safe = function
  | 'a' .. 'z'
  | 'A' .. 'Z'
  | '0' .. '9'
  | '-' | '_' | '.' | '/' | ',' | ':' | '@' | '+' | '=' ->
      true
  | _ -> false

let shell_word s =
  if (not (String.equal s "")) && String.for_all is_safe s then s
  else Filename.quote s

let to_shell command = String.concat " " (List.map shell_word (render command))
