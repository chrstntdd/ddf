open! Import

let is_confirm_line line =
  match String.lowercase_ascii (String.trim line) with
  | "y" | "yes" -> true
  | _ -> false

let confirm (ctx : Ctx.t) question =
  ctx.stdin_tty
  &&
  (ctx.err (question ^ " [y/N]");
   match ctx.read_line () with Some l -> is_confirm_line l | None -> false)
