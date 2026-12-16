open! Import

let run (ctx : Ctx.t) ~anywhere : Ctx.Exit_code.outcome =
  let scope : Ledger.scope = if anywhere then Everywhere else Under ctx.cwd in
  let view = Ledger.load ctx (Store.resolve ctx) in
  let lines =
    Render.list ~now:(ctx.now ()) ~cwd:ctx.cwd ~retention:Gc.retention
      ~short:(Ledger.short view)
      ~is_dir:(fun p -> Fs.is_dir (Paths.to_string p))
      (Ledger.ops (Ledger.restorable scope view))
  in
  (match lines with
  | [] ->
      ctx.err
        (if anywhere then "nothing to restore"
         else
           Printf.sprintf "nothing to restore under %s"
             (Paths.to_string ctx.cwd))
  | _ -> List.iter ctx.out lines);
  `Ok
