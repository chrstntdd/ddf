type reason =
  | Root
  | Home
  | Cwd_or_ancestor
  | Home_toplevel
  | Git_root
  | Store_dir
  | Contains_store

let check ~home:_ ~cwd:_ ~stores:_ _ = failwith "unimplemented: Guard.check"
let describe _ = failwith "unimplemented: Guard.describe"
