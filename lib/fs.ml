open! Import

external rename_noreplace : string -> string -> unit = "ddf_rename_noreplace"

let exists path =
  match Unix.lstat path with _ -> true | exception Unix.Unix_error _ -> false

let is_dir path =
  match Unix.lstat path with
  | { st_kind = S_DIR; _ } -> true
  | _ -> false
  | exception Unix.Unix_error _ -> false
