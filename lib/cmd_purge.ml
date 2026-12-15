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
      ctx.err ("ddf: " ^ msg);
      Failed

let describe_candidate ~cwd : Ledger.target -> string = function
  | Op op -> Printf.sprintf "  op %s" (Ids.to_string op.op_id)
  | Item item ->
      Printf.sprintf "  item %s  %s"
        (Ids.to_string item.item_id)
        (Paths.display ~cwd item.src)

let items_of_target : Ledger.target -> Ledger.item list = function
  | Op op -> op.items
  | Item item -> [ item ]

let dedupe items =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun (item : Ledger.item) ->
      let key = (item.store.root, item.item_id) in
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
        | Missing ->
            ( picked,
              errors
              @ [
                  Printf.sprintf
                    "ddf: no restorable item or operation matches '%s'" arg;
                ] )
        | Ambiguous candidates ->
            ( picked,
              errors
              @ Printf.sprintf "ddf: '%s' matches more than one target:" arg
                :: List.map (describe_candidate ~cwd:ctx.cwd) candidates )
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

let purge (ctx : Ctx.t) ~yes ~quiet items : Ctx.Exit_code.t =
  if not (confirmed ctx ~yes items) then (
    ctx.err "ddf: purge cancelled";
    Failed)
  else
    let results = Gc.purge_items ctx items in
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
        ctx.err
          (Printf.sprintf "ddf: cannot purge '%s': %s"
             (Paths.display ~cwd:ctx.cwd item.src)
             msg))
      failures;
    if failures = [] then Ok else Failed

let run_selected (ctx : Ctx.t) ~yes ~quiet targets : Ctx.Exit_code.t =
  let items =
    Ledger.load ctx (Store.readable ctx) |> List.filter is_restorable
  in
  match select ctx items targets with
  | Error lines ->
      List.iter ctx.err lines;
      Failed
  | Ok [] ->
      ctx.err "nothing to purge";
      Ok
  | Ok selected -> purge ctx ~yes ~quiet selected

let run (ctx : Ctx.t) ~yes ~expired_only ~quiet targets : Ctx.Exit_code.t =
  match (expired_only, targets) with
  | true, _ :: _ ->
      ctx.err "ddf: --expired does not take targets";
      Usage
  | true, [] -> run_expired ctx ~quiet
  | false, _ when (not yes) && not ctx.stdin_tty ->
      ctx.err "ddf: purge needs -y when stdin is not a terminal";
      Usage
  | false, _ -> run_selected ctx ~yes ~quiet targets
