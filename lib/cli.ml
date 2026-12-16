open! Import
open Cmdliner

let version = "0.1.0"

let exits =
  List.map
    (fun code ->
      Cmd.Exit.info (Ctx.Exit_code.to_int code) ~doc:(Ctx.Exit_code.doc code))
    [ `Ok; `Failed; `Usage ]

let description paragraphs =
  `S Manpage.s_description :: List.map (fun p -> `P p) paragraphs

let anywhere_flag =
  Arg.(
    value & flag
    & info [ "anywhere" ]
        ~doc:
          "Look at every operation, not only those under the current directory.")

let discard_term =
  let force =
    Arg.(
      value & flag
      & info [ "f"; "force" ]
          ~doc:
            "Discard paths the guard protects, such as a git repository root \
             or the current directory.")
  in
  let paths =
    Arg.(
      non_empty & pos_all string []
      & info [] ~docv:"PATH"
          ~doc:"A file or directory to discard. At least one is required.")
  in
  Term.(
    const (fun force paths -> Command.Discard { force; paths }) $ force $ paths)

let undo_cmd =
  let targets =
    Arg.(
      value & pos_all string []
      & info [] ~docv:"TARGET"
          ~doc:
            "An operation or item ID prefix, or a path. Without targets, ddf \
             restores the newest operation.")
  in
  Cmd.v
    (Cmd.info "undo" ~exits ~doc:"Restore discarded items."
       ~man:
         (description
            [
              "Without $(i,TARGET), restores every restorable item of the \
               newest operation. Run $(b,undo) again to restore the operation \
               before that one. There is no redo.";
              "With targets, restores each one. A target is a unique ID prefix \
               of an operation or an item, with at least 4 characters, or a \
               path. If the same path was discarded more than once, the newest \
               restorable copy wins.";
              "Missing parent directories are created. If the original path \
               exists, ddf restores the item next to it as \
               $(i,NAME).restored-$(i,ID).";
              "Items without a conflict are restored even when others fail. \
               Any failure exits 1.";
            ]))
    Term.(const (fun targets -> Command.Undo { targets }) $ targets)

let list_cmd =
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
    Term.(const (fun anywhere -> Command.List { anywhere }) $ anywhere_flag)

let purge_cmd =
  let yes =
    Arg.(
      value & flag
      & info [ "y"; "yes" ]
          ~doc:"Do not ask. Required when stdin is not a terminal.")
  in
  let targets =
    Arg.(
      value & pos_all string []
      & info [] ~docv:"TARGET"
          ~doc:
            "An operation or item ID prefix, or a path. Without targets, ddf \
             purges every item that $(b,list) shows.")
  in
  let purge yes anywhere targets =
    match (anywhere, targets) with
    | true, _ :: _ ->
        `Error (true, "--anywhere applies only when no TARGET is given")
    | _ -> `Ok (Command.Purge { yes; anywhere; targets })
  in
  Cmd.v
    (Cmd.info "purge" ~exits ~doc:"Delete items from the graveyard for good."
       ~man:
         (description
            [
              "Deletes items from the graveyard for good. They can no longer \
               be restored.";
              "Without $(i,TARGET), ddf purges every item under the current \
               directory, or every item in the store with $(b,--anywhere). \
               With targets, it purges only those. Targets resolve as they do \
               for $(b,undo).";
              "On a terminal, ddf asks before it deletes. Without a terminal \
               it needs $(b,-y), or it exits 1.";
            ]))
    Term.(ret (const purge $ yes $ anywhere_flag $ targets))

let commands = [ undo_cmd; list_cmd; purge_cmd ]

let info =
  Cmd.info "ddf" ~version ~exits
    ~doc:"Discard files fast, and restore them for 3 days."
    ~envs:
      (List.map
         (fun (v : Env.t) -> Cmd.Env.info v.name ~doc:v.doc)
         Env.documented)
    ~man:
      ([
         `S Manpage.s_synopsis;
         `P "$(b,ddf) [$(b,-f)] $(i,PATH)...";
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
let group = Cmd.group ~default:discard_term info commands
let is_subcommand word = List.mem ~equal:String.equal word Command.subcommands

let cmd_for argv =
  match Array.to_list argv with
  | _ :: first :: _
    when (not (String.starts_with ~prefix:"-" first))
         && not (is_subcommand first) ->
      discard_cmd
  | _ -> group

let parse argv : (Command.t, Ctx.Exit_code.t) result =
  match Cmd.eval_value ~argv (cmd_for argv) with
  | Ok (`Ok command) -> Ok command
  | Ok (`Help | `Version) -> Error `Ok
  | Error (`Parse | `Term) -> Error `Usage
  | Error `Exn -> Error `Failed

let dispatch ctx : Command.t -> _ = function
  | Discard { force; paths } -> Cmd_discard.run ctx ~force paths
  | Undo { targets } -> Cmd_undo.run ctx targets
  | List { anywhere } -> Cmd_list.run ctx ~anywhere
  | Purge { yes; anywhere; targets } -> Cmd_purge.run ctx ~yes ~anywhere targets

type mode = Gc_pass | Command_line

(* Gc.maybe_spawn runs ddf with DDF_GC=1 and no arguments. A DDF_GC the user
   left exported must not turn [ddf PATH] into a silent no-op, so arguments
   always mean the command line. *)
let mode (ctx : Ctx.t) argv =
  match (Env.get ctx Env.ddf_gc, argv) with
  | Some "1", [| _ |] -> Gc_pass
  | _ -> Command_line

let main (ctx : Ctx.t) argv =
  match mode ctx argv with
  | Gc_pass -> (
      match Gc.run_expired ctx (Store.resolve ctx) with
      | Ok _ -> Ctx.Exit_code.to_int `Ok
      | Error _ -> Ctx.Exit_code.to_int `Failed)
  | Command_line -> (
      match parse argv with
      | Ok command -> Ctx.Exit_code.to_int (dispatch ctx command)
      | Error code -> Ctx.Exit_code.to_int code)

let startup_report : Ctx.startup_error -> Report.t = function
  | No_working_directory message ->
      Report.make "NO WORKING DIRECTORY"
        [
          Text "I cannot find the current directory. It may have been deleted:";
          Indented [ message ];
          Text
            "Hint: Change to a directory that exists and run the command again.";
        ]
  | Home_not_set ->
      Report.make "HOME NOT SET"
        [
          Text
            "I need HOME to find the store and the directories I protect, but \
             it is not set.";
          Text
            "Hint: Set HOME to your home directory and run the command again.";
        ]

let run_process () =
  match Ctx.of_process () with
  | Ok ctx -> main ctx Sys.argv
  | Error error ->
      List.iter prerr_endline (Report.render (startup_report error));
      Ctx.Exit_code.to_int `Failed
