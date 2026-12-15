type kind =
  | Discarded
  | Discard_failed
  | Restored
  | Restore_failed
  | Purged
  | Observed_expired
  | Gc_ran

let kind_to_string _ = failwith "unimplemented: Events.kind_to_string"
let kind_of_string _ = failwith "unimplemented: Events.kind_of_string"

type draft = {
  ts : float;
  op_id : Ids.t;
  item_id : Ids.t option;
  kind : kind;
  src : string option;
  dest : string option;
  actor : string;
  cwd : string;
  argv : string;
  detail : string option;
}

type t = { seq : int; event : draft }
type db = unit

let open_db _ = failwith "unimplemented: Events.open_db"
let close _ = failwith "unimplemented: Events.close"
let with_db _ _ = failwith "unimplemented: Events.with_db"
let append _ _ = failwith "unimplemented: Events.append"
let all _ = failwith "unimplemented: Events.all"
let last_gc _ = failwith "unimplemented: Events.last_gc"
