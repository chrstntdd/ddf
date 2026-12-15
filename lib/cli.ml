open Cmdliner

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

let version = "0.1.0"

let exits =
  [
    Cmd.Exit.info 0 ~doc:"on success.";
    Cmd.Exit.info 1 ~doc:"when an item failed, or there was nothing to undo.";
    Cmd.Exit.info 2
      ~doc:"on a usage error, or when $(b,-y) was required and not given.";
  ]

let description paragraphs =
  `S Manpage.s_description :: List.map (fun p -> `P p) paragraphs

let anywhere_flag =
  Arg.(
    value & flag
    & info [ "anywhere" ]
        ~doc:
          "Look at every operation, not only those under the current directory.")

let discard_term =
  let interactive =
    Arg.(
      value & flag
      & info [ "i" ]
          ~doc:"Ask before each item. ddf only asks when stdin is a terminal.")
  in
  let yolo =
    Arg.(
      value & flag
      & info [ "y"; "yolo" ]
          ~doc:"Ignore missing paths and skip the safety guard.")
  in
  let paths =
    Arg.(
      non_empty & pos_all string []
      & info [] ~docv:"PATH"
          ~doc:"A file or directory to discard. At least one is required.")
  in
  Term.(
    const (fun interactive yolo paths -> Discard { interactive; yolo; paths })
    $ interactive $ yolo $ paths)

let undo_cmd =
  let target =
    Arg.(
      value
      & pos 0 (some string) None
      & info [] ~docv:"TARGET"
          ~doc:
            "An operation or item ID prefix, or a path. Without it, ddf picks \
             the newest operation.")
  in
  Cmd.v
    (Cmd.info "undo" ~exits ~doc:"Restore the items of the latest discard."
       ~man:
         (description
            [
              "Restores every restorable item of one operation.";
              "Without $(i,TARGET), ddf picks the newest operation that has a \
               restorable item under the current directory. Use \
               $(b,--anywhere) to drop the directory limit.";
              "Run $(b,undo) again to pick the operation before that one. \
               There is no redo.";
              "Missing parent directories are created. If the original path \
               exists, ddf restores the item next to it as \
               $(i,NAME).restored-$(i,ID).";
              "With nothing to undo, ddf prints a note and exits 1.";
            ]))
    Term.(
      const (fun anywhere target -> Undo { anywhere; target })
      $ anywhere_flag $ target)

let restore_cmd =
  let targets =
    Arg.(
      non_empty & pos_all string []
      & info [] ~docv:"TARGET"
          ~doc:
            "An operation or item ID prefix, or a path. At least one is \
             required.")
  in
  Cmd.v
    (Cmd.info "restore" ~exits ~doc:"Restore single items or whole operations."
       ~man:
         (description
            [
              "Restores each $(i,TARGET). A target is a unique ID prefix of an \
               operation or an item, with at least 4 characters. Or it is a \
               path. If the same path was discarded more than once, the newest \
               restorable copy wins.";
              "An operation restores all its restorable items.";
              "Missing parent directories are created. If the original path \
               exists, ddf restores the item next to it as \
               $(i,NAME).restored-$(i,ID).";
              "Items without a conflict are restored even when others fail. \
               Any failure exits 1.";
            ]))
    Term.(const (fun targets -> Restore { targets }) $ targets)

let list_cmd =
  let all =
    Arg.(
      value & flag
      & info [ "all" ]
          ~doc:
            "Also show restored, expired and purged items, with a status after \
             each path.")
  in
  Cmd.v
    (Cmd.info "list" ~exits ~doc:"Show what can be restored."
       ~man:
         (description
            [
              "Shows restorable items under the current directory, newest \
               operation first, grouped by operation.";
              "Each operation shows its short ID, its age, the time left \
               before ddf deletes it, and the command that made it.";
            ]))
    Term.(
      const (fun anywhere all -> List { anywhere; all }) $ anywhere_flag $ all)

let purge_cmd =
  let yes =
    Arg.(
      value & flag
      & info [ "y"; "yes" ]
          ~doc:"Do not ask. Required when stdin is not a terminal.")
  in
  let expired_only =
    Arg.(
      value & flag
      & info [ "expired" ]
          ~doc:"Purge only items older than 3 days. This never asks.")
  in
  let quiet =
    Arg.(value & flag & info [ "quiet" ] ~doc:"Print nothing on success.")
  in
  let targets =
    Arg.(
      value & pos_all string []
      & info [] ~docv:"TARGET"
          ~doc:
            "An operation or item ID prefix, or a path. Without targets, ddf \
             purges every item.")
  in
  Cmd.v
    (Cmd.info "purge" ~exits ~doc:"Delete items from the graveyard for good."
       ~man:
         (description
            [
              "Deletes items from the graveyard for good. They can no longer \
               be restored.";
              "Without $(i,TARGET), ddf purges every item. With targets, it \
               purges only those. Targets resolve as they do for $(b,restore).";
              "On a terminal, ddf asks before it deletes. Without a terminal \
               it needs $(b,-y), or it exits 2.";
            ]))
    Term.(
      const (fun yes expired_only quiet targets ->
          Purge { yes; expired_only; quiet; targets })
      $ yes $ expired_only $ quiet $ targets)

let subcommands = [ undo_cmd; restore_cmd; list_cmd; purge_cmd ]

let info =
  Cmd.info "ddf" ~version ~exits
    ~doc:"Discard files fast, and restore them for 3 days."
    ~envs:
      [
        Cmd.Env.info "DDF_HOME"
          ~doc:
            "The store to use. Set it to a writable directory on the same \
             volume as the files you discard.";
        Cmd.Env.info "DDF_ACTOR"
          ~doc:"Who ran the command, as recorded in the log. Defaults to user.";
      ]
    ~man:
      ([
         `S Manpage.s_synopsis;
         `P "$(b,ddf) [$(b,-i)] [$(b,-y)] $(i,PATH)...";
         `P "$(b,ddf) $(i,COMMAND) [$(i,OPTION)]... [$(i,ARG)]...";
       ]
      @ description
          [
            "Moves each $(i,PATH) into a graveyard with one rename. A discard \
             takes the same time for one byte or one million files. You can \
             restore anything for 3 days. After that, ddf deletes it.";
            "A command name matches exactly. Any other first argument is a \
             path to discard, so $(b,ddf pur) discards a file named $(b,pur). \
             To discard a file named like a command, write $(b,ddf ./undo) or \
             $(b,ddf -- undo).";
          ])

let discard_cmd = Cmd.v info discard_term
let group = Cmd.group ~default:discard_term info subcommands

let is_subcommand word =
  List.exists (fun cmd -> Cmd.name cmd = word) subcommands

let cmd_for argv =
  match Array.to_list argv with
  | _ :: first :: _
    when (not (String.starts_with ~prefix:"-" first))
         && not (is_subcommand first) ->
      discard_cmd
  | _ -> group

let parse argv =
  match Cmd.eval_value ~argv (cmd_for argv) with
  | Ok (`Ok command) -> Ok command
  | Ok (`Help | `Version) -> Error 0
  | Error (`Parse | `Term) -> Error 2
  | Error `Exn -> Error 1

let dispatch ctx = function
  | Discard { interactive; yolo; paths } ->
      Cmd_discard.run ctx ~interactive ~yolo paths
  | Undo { anywhere; target } -> Cmd_restore.undo ctx ~anywhere target
  | Restore { targets } -> Cmd_restore.restore ctx targets
  | List { anywhere; all } -> Cmd_list.run ctx ~anywhere ~all
  | Purge { yes; expired_only; quiet; targets } ->
      Cmd_purge.run ctx ~yes ~expired_only ~quiet targets

let main ctx argv =
  match parse argv with
  | Ok command -> Ctx.Exit_code.to_int (dispatch ctx command)
  | Error code -> code
