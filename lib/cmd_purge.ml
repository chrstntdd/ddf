let plural n word =
  if n = 1 then Printf.sprintf "%d %s" n word
  else Printf.sprintf "%d %ss" n word

let is_restorable (item : Ledger.item) = item.status = Restorable

let run_expired (ctx : Ctx.t) ~quiet : Ctx.Exit_code.t =
  match Gc.run_expired ctx (Store.resolve ctx) with
  | Ok n ->
      if not quiet then ctx.err ("purged " ^ plural n "item");
      Ok
  | Error msg ->
      Report.print ctx
        (Report.make "PURGE INCOMPLETE"
           Report.
             [ Text "I could not purge every expired item:"; Indented [ msg ] ]);
      Failed

let describe_candidate ~cwd : Ledger.target -> string = function
  | Op op -> Printf.sprintf "op %s" (Ids.to_string op.op_id)
  | Item item ->
      Printf.sprintf "item %s  %s"
        (Ids.to_string item.item_id)
        (Paths.display ~cwd item.src)

let items_of_target : Ledger.target -> Ledger.item list = function
  | Op op -> op.items
  | Item item -> [ item ]

let dedupe items =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun (item : Ledger.item) ->
      let key = item.item_id in
      let fresh = not (Hashtbl.mem seen key) in
      Hashtbl.replace seen key ();
      fresh)
    items

let select (ctx : Ctx.t) items targets =
  match targets with
  | [] -> Ok items
  | _ ->
      let resolve (picked, errors) arg =
        match Ledger.resolve_target ~cwd:ctx.cwd items arg with
        | Unique target -> (picked @ items_of_target target, errors)
        | Missing -> (picked, errors @ [ Report.no_match arg ])
        | Ambiguous candidates ->
            ( picked,
              errors
              @ [
                  Report.ambiguous arg
                    (List.map (describe_candidate ~cwd:ctx.cwd) candidates);
                ] )
      in
      let picked, errors = List.fold_left resolve ([], []) targets in
      if errors = [] then Ok (dedupe picked) else Error errors

let confirmed (ctx : Ctx.t) ~yes items =
  yes
  ||
  let ops = List.length (Ledger.ops items) in
  Prompt.confirm ctx
    (Printf.sprintf "permanently delete %s from %s?"
       (plural (List.length items) "item")
       (plural ops "op"))

let purge (ctx : Ctx.t) store ~yes ~quiet items : Ctx.Exit_code.t =
  if not (confirmed ctx ~yes items) then (
    ctx.err "cancelled, nothing purged";
    Failed)
  else
    let results = Gc.purge_items ctx store items in
    let failures =
      List.filter_map
        (fun ((item : Ledger.item), result) ->
          match result with Ok () -> None | Error msg -> Some (item, msg))
        results
    in
    if not quiet then
      ctx.err
        ("purged " ^ plural (List.length results - List.length failures) "item");
    List.iter
      (fun ((item : Ledger.item), msg) ->
        let path = Paths.display ~cwd:ctx.cwd item.src in
        Report.print ctx
          (Report.make "CANNOT PURGE"
             Report.
               [
                 Text
                   (Printf.sprintf "I could not delete '%s' from the graveyard:"
                      path);
                 Indented [ msg ];
               ]))
      failures;
    if failures = [] then Ok else Failed

let run_selected (ctx : Ctx.t) ~yes ~quiet targets : Ctx.Exit_code.t =
  let store = Store.resolve ctx in
  let items = Ledger.load ctx store |> List.filter is_restorable in
  match select ctx items targets with
  | Error reports ->
      List.iter (Report.print ctx) reports;
      Failed
  | Ok [] ->
      ctx.err "nothing to purge";
      Ok
  | Ok selected -> purge ctx store ~yes ~quiet selected

let run (ctx : Ctx.t) ~yes ~expired_only ~quiet targets : Ctx.Exit_code.t =
  match (expired_only, targets) with
  | true, _ :: _ ->
      Report.print ctx
        (Report.make "CONFLICTING OPTIONS"
           [
             Text
               "--expired purges everything older than 3 days, so it does not \
                take targets.";
           ]);
      Usage
  | true, [] -> run_expired ctx ~quiet
  | false, _ when (not yes) && not ctx.stdin_tty ->
      Report.print ctx
        (Report.make "CONFIRMATION NEEDED"
           Report.
             [
               Text
                 "A purge deletes items for good, so I ask first. I cannot ask \
                  here because stdin is not a terminal.";
               Text "Hint: Pass -y to purge without asking.";
             ]);
      Usage
  | false, _ -> run_selected ctx ~yes ~quiet targets
