open! Import

type block = Text of string | Indented of string list
type t = { title : string; body : block list }

let make title body = { title; body }
let width = 80

let wrap text =
  let add (lines, line) word =
    if String.equal line "" then (lines, word)
    else if String.length line + 1 + String.length word <= width then
      (lines, line ^ " " ^ word)
    else (line :: lines, word)
  in
  let words =
    List.filter
      (fun w -> not (String.equal w ""))
      (String.split_on_char ' ' text)
  in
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

let no_match arg =
  make "NOTHING MATCHES"
    [
      Text
        (Printf.sprintf
           "I cannot find a discarded item or operation that matches '%s'." arg);
      Text "Hint: This shows everything you can restore:";
      Indented [ Command.to_shell (List { anywhere = true }) ];
    ]

let ambiguous arg candidates =
  make "AMBIGUOUS TARGET"
    [
      Text (Printf.sprintf "'%s' matches more than one thing:" arg);
      Indented candidates;
      Text "Hint: Use a longer ID prefix to pick one.";
    ]
