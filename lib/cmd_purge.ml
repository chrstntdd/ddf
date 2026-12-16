let plural n word =
  if n = 1 then Printf.sprintf "%d %s" n word
  else Printf.sprintf "%d %ss" n word

let is_restorable (item : Ledger.item) = item.status = Restorable

let describe_candidate ~cwd : Ledger.target -> string = function
  | Op op -> Printf.sprintf "op %s" (Ids.to_string op.op_id)
  | Item item ->
      Printf.sprintf "item %s  %s"
        (Ids.to_string item.item_id)
        (Paths.display ~cwd item.src)

let restorable_items : Ledger.target -> Ledger.item list = function
  | Op op -> List.filter is_restorable op.items
  | Item item -> List.filter is_restorable [ item ]

let dedupe items =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun (item : Ledger.item) ->
      let key = item.item_id in
      let fresh = not (Hashtbl.mem seen key) in
      Hashtbl.replace seen key ();
      fresh)
    items

let select (ctx : Ctx.t) ~anywhere view targets =
  match targets with
  | [] ->
      Ok
        (Ledger.restorable
           (if anywhere then Everywhere else Under ctx.cwd)
           view)
  | _ ->
      let resolve (picked, errors) arg =
        let missing = (picked, errors @ [ Report.no_match arg ]) in
        match Ledger.resolve_target ~cwd:ctx.cwd view arg with
        | Unique target -> (
            match restorable_items target with
            | [] -> missing
            | items -> (picked @ items, errors))
        | Missing -> missing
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

let purge (ctx : Ctx.t) store ~yes items : Ctx.Exit_code.outcome =
  if not (confirmed ctx ~yes items) then (
    ctx.err "cancelled, nothing purged";
    `Failed)
  else
    let results = Gc.purge_items ctx store items in
    let failures =
      List.filter_map
        (fun ((item : Ledger.item), result) ->
          match result with Ok () -> None | Error msg -> Some (item, msg))
        results
    in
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
    if failures = [] then `Ok else `Failed

let confirmation_needed ~anywhere targets =
  Report.make "CONFIRMATION NEEDED"
    Report.
      [
        Text
          "A purge deletes items for good, so I ask first. I cannot ask here \
           because stdin is not a terminal.";
        Text "Hint: To purge without asking, run:";
        Indented [ Command.to_shell (Purge { yes = true; anywhere; targets }) ];
      ]

let nothing_to_purge (ctx : Ctx.t) ~anywhere =
  ctx.err
    (if anywhere then "nothing to purge"
     else Printf.sprintf "nothing to purge under %s" ctx.cwd)

let run (ctx : Ctx.t) ~yes ~anywhere targets : Ctx.Exit_code.outcome =
  let store = Store.resolve ctx in
  match select ctx ~anywhere (Ledger.load ctx store) targets with
  | Error reports ->
      List.iter (Report.print ctx) reports;
      `Failed
  | Ok [] ->
      nothing_to_purge ctx ~anywhere;
      `Ok
  | Ok _ when (not yes) && not ctx.stdin_tty ->
      Report.print ctx (confirmation_needed ~anywhere targets);
      `Failed
  | Ok selected -> purge ctx store ~yes selected
