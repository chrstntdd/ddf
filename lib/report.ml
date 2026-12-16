type block = Text of string | Indented of string list
type t = { title : string; body : block list }

let make title body = { title; body }
let width = 80

let wrap text =
  let add (lines, line) word =
    if line = "" then (lines, word)
    else if String.length line + 1 + String.length word <= width then
      (lines, line ^ " " ^ word)
    else (line :: lines, word)
  in
  let words = List.filter (( <> ) "") (String.split_on_char ' ' text) in
  let lines, last = List.fold_left add ([], "") words in
  List.rev (last :: lines)

let block_lines = function
  | Text s -> wrap s
  | Indented lines -> List.map (fun l -> "    " ^ l) lines

let render report =
  let blocks = List.map block_lines report.body in
  ("-- " ^ report.title) :: ""
  :: List.concat (List.map (fun b -> b @ [ "" ]) blocks)

let print (ctx : Ctx.t) report = List.iter ctx.err (render report)

let is_safe = function
  | 'a' .. 'z'
  | 'A' .. 'Z'
  | '0' .. '9'
  | '-' | '_' | '.' | '/' | ',' | ':' | '@' | '+' | '=' ->
      true
  | _ -> false

let shell_word s =
  if s <> "" && String.for_all is_safe s then s else Filename.quote s

let no_match arg =
  make "NOTHING MATCHES"
    [
      Text
        (Printf.sprintf
           "I cannot find a discarded item or operation that matches '%s'." arg);
      Text "Hint: `ddf list --anywhere` shows everything you can restore.";
    ]

let ambiguous arg candidates =
  make "AMBIGUOUS TARGET"
    [
      Text (Printf.sprintf "'%s' matches more than one thing:" arg);
      Indented candidates;
      Text "Hint: Use a longer ID prefix to pick one.";
    ]
