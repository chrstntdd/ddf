open! Import

let is_dir path =
  match Unix.lstat path with
  | { st_kind = S_DIR; _ } -> true
  | _ -> false
  | exception Unix.Unix_error _ -> false

let run (ctx : Ctx.t) ~anywhere : Ctx.Exit_code.outcome =
  let scope : Ledger.scope = if anywhere then Everywhere else Under ctx.cwd in
  let view = Ledger.load ctx (Store.resolve ctx) in
  let lines =
    Render.list ~now:(ctx.now ()) ~cwd:ctx.cwd ~retention:Gc.retention
      ~short:(Ledger.short view) ~is_dir
      (Ledger.ops (Ledger.restorable scope view))
  in
  (match lines with
  | [] ->
      ctx.err
        (if anywhere then "nothing to restore"
         else Printf.sprintf "nothing to restore under %s" ctx.cwd)
  | _ -> List.iter ctx.out lines);
  `Ok
