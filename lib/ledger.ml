type status = Restorable | Restored | Expired | Purged

type item = {
  item_id : Ids.t;
  op_id : Ids.t;
  src : string;
  dest : string;
  discarded_at : float;
  argv : string;
  status : status;
  store : Store.t;
}

type op = {
  op_id : Ids.t;
  argv : string;
  discarded_at : float;
  store : Store.t;
  items : item list;
}

let project _ _ = failwith "unimplemented: Ledger.project"
let load _ _ = failwith "unimplemented: Ledger.load"
let ops _ = failwith "unimplemented: Ledger.ops"
let in_scope ~cwd:_ _ = failwith "unimplemented: Ledger.in_scope"

type target = Op of op | Item of item

let resolve_target ~cwd:_ _ _ = failwith "unimplemented: Ledger.resolve_target"
let next_undo ~cwd:_ ~anywhere:_ _ = failwith "unimplemented: Ledger.next_undo"
