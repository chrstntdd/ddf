type kind = Env | Local | Global
type t = { kind : kind; root : string; db : string; graveyard : string }

let of_root kind root =
  {
    kind;
    root;
    db = Filename.concat root "ddf.db";
    graveyard = Filename.concat root "graveyard";
  }

let global_root _ = failwith "unimplemented: Store.global_root"
let find_local _ = failwith "unimplemented: Store.find_local"
let resolve _ = failwith "unimplemented: Store.resolve"
let readable _ = failwith "unimplemented: Store.readable"
let ensure _ = failwith "unimplemented: Store.ensure"
let label _ = failwith "unimplemented: Store.label"
