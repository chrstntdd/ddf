open! Import

let strip_trailing_slashes s =
  let rec last i = if i > 0 && Char.equal s.[i] '/' then last (i - 1) else i in
  if String.equal s "" then s
  else String.sub s 0 (last (String.length s - 1) + 1)

let resolve_src ~cwd arg =
  let arg = strip_trailing_slashes arg in
  let abs = if Filename.is_relative arg then Filename.concat cwd arg else arg in
  let base = Filename.basename abs in
  try
    if String.equal base "." || String.equal base ".." || String.equal abs "/"
    then Ok (Unix.realpath abs)
    else
      let parent = Unix.realpath (Filename.dirname abs) in
      Ok
        (if String.equal parent "/" then "/" ^ base
         else Filename.concat parent base)
  with Unix.Unix_error (e, _, _) -> Error (Unix.error_message e)

let resolve_lenient ~cwd arg =
  match resolve_src ~cwd arg with
  | Ok path -> path
  | Error _ ->
      let arg = strip_trailing_slashes arg in
      let abs =
        if Filename.is_relative arg then Filename.concat cwd arg else arg
      in
      let rec go dir missing =
        match Unix.realpath dir with
        | real -> List.fold_left Filename.concat real missing
        | exception Unix.Unix_error _ ->
            let parent = Filename.dirname dir in
            if String.equal parent dir then
              List.fold_left Filename.concat dir missing
            else go parent (Filename.basename dir :: missing)
      in
      go abs []

let is_under ~root path =
  String.equal path root || String.equal root "/"
  || String.starts_with ~prefix:(root ^ "/") path

let display ~cwd path =
  if String.equal path cwd then "."
  else if (not (String.equal cwd "/")) && is_under ~root:cwd path then
    String.sub path
      (String.length cwd + 1)
      (String.length path - String.length cwd - 1)
  else if String.equal cwd "/" && not (String.equal path "/") then
    String.sub path 1 (String.length path - 1)
  else path
