let is_dir path =
  match Unix.lstat path with
  | { st_kind = S_DIR; _ } -> true
  | _ -> false
  | exception Unix.Unix_error _ -> false

let run (ctx : Ctx.t) ~anywhere ~all : Ctx.Exit_code.t =
  let items = Ledger.load ctx (Store.readable ctx) in
  let shown =
    if anywhere then items else List.filter (Ledger.in_scope ~cwd:ctx.cwd) items
  in
  let lines =
    Render.list ~now:(ctx.now ()) ~cwd:ctx.cwd ~retention:Gc.retention ~all
      ~is_dir (Ledger.ops shown)
  in
  (match lines with
  | [] ->
      ctx.err
        (if anywhere then "nothing to restore"
         else Printf.sprintf "nothing to restore under %s" ctx.cwd)
  | _ -> List.iter ctx.out lines);
  Ok
