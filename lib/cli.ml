type command =
  | Discard of { interactive : bool; yolo : bool; paths : string list }
  | Undo of { anywhere : bool; target : string option }
  | Restore of { targets : string list }
  | List of { anywhere : bool; all : bool }
  | Purge of {
      yes : bool;
      expired_only : bool;
      quiet : bool;
      targets : string list;
    }

let parse _ = failwith "unimplemented: Cli.parse"
let dispatch _ _ = failwith "unimplemented: Cli.dispatch"
let main _ _ = failwith "unimplemented: Cli.main"
