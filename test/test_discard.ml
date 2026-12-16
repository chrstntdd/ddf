open Lib
module T = Test_support

type world = { tmp : string; home : string; cwd : string; root : string }

let ( // ) = Filename.concat

let with_world f =
  T.with_tmp_dir (fun tmp ->
      let w =
        {
          tmp;
          home = tmp // "home";
          cwd = tmp // "work";
          root = tmp // "store";
        }
      in
      T.mkdir_p w.home;
      T.mkdir_p w.cwd;
      f w)

type result = { ctx : Ctx.t; code : int; out : string list; err : string list }

let run ?env ?(yolo = false) ?(interactive = false) ?stdin_tty ?input w args =
  let env = Option.value env ~default:[ ("DDF_HOME", w.root) ] in
  let ctx, io =
    T.ctx ~env ?stdin_tty ?input ~argv:("ddf" :: args) ~cwd:w.cwd ~home:w.home
      ()
  in
  let code = Cmd_discard.run ctx ~interactive ~yolo args in
  {
    ctx;
    code = Ctx.Exit_code.to_int code;
    out = T.lines io.out;
    err = T.lines io.err;
  }

let events_at root =
  match Events.with_db (root // "ddf.db") Events.all with
  | Ok events -> List.map (fun (e : Events.t) -> e.event) events
  | Error e -> failwith e

let events w = events_at w.root
let of_kind kind = List.filter (fun (e : Events.draft) -> e.kind = kind)
let id_string = function Some id -> Ids.to_string id | None -> "<none>"

let kinds events =
  List.map (fun (e : Events.draft) -> Events.kind_to_string e.kind) events

let distinct f events = List.sort_uniq compare (List.map f events)

let short_op root =
  let events = events_at root in
  let ids =
    List.concat_map
      (fun (e : Events.draft) -> e.op_id :: Option.to_list e.item_id)
      events
  in
  Ids.short ~all:ids (List.hd events).op_id

let graveyard_dest w (e : Events.draft) =
  w.root // "graveyard" // id_string e.item_id
  // Filename.basename (Option.get e.src)

let graveyard_entries w = Array.to_list (Sys.readdir (w.root // "graveyard"))
let contains text sub = T.contains ~sub text
let check_int = Alcotest.(check int)
let check_bool = Alcotest.(check bool)
let check_string = Alcotest.(check string)
let check_strings = Alcotest.(check (list string))
let check_opt = Alcotest.(check (option string))

let summary_line ~target ~count ~short =
  Printf.sprintf "discarded %d %s%s (op %s) · undo: ddf undo %s" count
    (if count = 1 then "item" else "items")
    target short short

let test_moves_a_file_and_a_directory_in_one_op () =
  with_world (fun w ->
      T.write_file (w.cwd // "a.txt") "alpha";
      T.write_file (w.cwd // "dir" // "inner" // "b.txt") "beta";
      let r = run w [ "a.txt"; "dir" ] in
      check_int "exit code" 0 r.code;
      check_bool "file left cwd" false (T.exists (w.cwd // "a.txt"));
      check_bool "dir left cwd" false (T.exists (w.cwd // "dir"));
      check_strings "events" [ "discarded"; "discarded" ] (kinds (events w));
      let discarded = of_kind Events.Discarded (events w) in
      check_int "one op" 1
        (List.length (distinct (fun (e : Events.draft) -> e.op_id) discarded));
      check_int "two items" 2
        (List.length (distinct (fun (e : Events.draft) -> e.item_id) discarded));
      let file, dir =
        match discarded with [ f; d ] -> (f, d) | _ -> assert false
      in
      check_opt "file src" (Some (w.cwd // "a.txt")) file.src;
      check_opt "dir src" (Some (w.cwd // "dir")) dir.src;
      check_string "file content at dest" "alpha"
        (T.read_file (graveyard_dest w file));
      check_string "directory tree at dest" "beta"
        (T.read_file (graveyard_dest w dir // "inner" // "b.txt"));
      check_strings "stdout stays empty" [] r.out)

let test_event_carries_actor_cwd_and_command_line () =
  with_world (fun w ->
      T.write_file (w.cwd // "a.txt") "";
      let env = [ ("DDF_HOME", w.root); ("DDF_ACTOR", "agent") ] in
      let _ = run ~env w [ "a.txt" ] in
      let e = List.hd (events w) in
      check_string "actor" "agent" e.actor;
      check_string "cwd" w.cwd e.cwd;
      check_string "argv" "ddf a.txt" e.argv;
      check_opt "dest" (Some (graveyard_dest w e)) e.dest)

let test_moved_items_are_restorable_in_the_ledger () =
  with_world (fun w ->
      T.write_file (w.cwd // "a.txt") "";
      T.write_file (w.cwd // "b.txt") "";
      let r = run w [ "a.txt"; "b.txt" ] in
      let items = Ledger.load r.ctx [ Store.of_root Store.Env w.root ] in
      check_int "two items" 2 (List.length items);
      List.iter
        (fun (i : Ledger.item) ->
          check_bool "restorable" true (i.status = Ledger.Restorable))
        items)

let test_graveyard_keeps_the_original_name_under_the_item_id () =
  with_world (fun w ->
      T.write_file (w.cwd // "my file.txt") "x";
      let _ = run w [ "my file.txt" ] in
      let e = List.hd (events w) in
      check_strings "graveyard holds only the item dir"
        [ id_string e.item_id ]
        (graveyard_entries w);
      check_strings "item dir holds the original name" [ "my file.txt" ]
        (Array.to_list
           (Sys.readdir (w.root // "graveyard" // id_string e.item_id))))

let test_each_invocation_logs_its_own_op_even_for_the_same_name () =
  with_world (fun w ->
      T.write_file (w.cwd // "a.txt") "one";
      let _ = run w [ "a.txt" ] in
      T.write_file (w.cwd // "a.txt") "two";
      let _ = run w [ "a.txt" ] in
      let discarded = of_kind Events.Discarded (events w) in
      check_int "two ops" 2
        (List.length (distinct (fun (e : Events.draft) -> e.op_id) discarded));
      check_strings "both copies kept" [ "one"; "two" ]
        (List.map (fun e -> T.read_file (graveyard_dest w e)) discarded))

let test_symlink_with_trailing_slash_moves_the_link_only () =
  with_world (fun w ->
      T.write_file (w.cwd // "real" // "keep.txt") "keep";
      Unix.symlink (w.cwd // "real") (w.cwd // "link");
      let r = run w [ "link/" ] in
      check_int "exit code" 0 r.code;
      check_bool "link gone" false (T.exists (w.cwd // "link"));
      check_string "target content intact" "keep"
        (T.read_file (w.cwd // "real" // "keep.txt"));
      let e = List.hd (events w) in
      check_opt "src is the link" (Some (w.cwd // "link")) e.src;
      check_string "graveyard holds the link" (w.cwd // "real")
        (Unix.readlink (graveyard_dest w e)))

let test_file_named_like_a_subcommand_is_discarded_as_a_path () =
  with_world (fun w ->
      T.write_file (w.cwd // "pur") "";
      let r = run w [ "pur" ] in
      check_int "exit code" 0 r.code;
      check_bool "moved" false (T.exists (w.cwd // "pur"));
      check_opt "src" (Some (w.cwd // "pur")) (List.hd (events w)).src)

let test_summary_for_several_items_is_plural () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      T.write_file (w.cwd // "b") "";
      let r = run w [ "a"; "b" ] in
      check_strings "stderr"
        [
          summary_line ~target:(" → " ^ w.root) ~count:2
            ~short:(short_op w.root);
        ]
        r.err)

let test_summary_for_one_item_is_singular () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      let r = run w [ "a" ] in
      check_strings "stderr"
        [
          summary_line ~target:(" → " ^ w.root) ~count:1
            ~short:(short_op w.root);
        ]
        r.err)

let test_summary_omits_the_store_for_the_global_store () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      let data = w.home // "data" in
      let r = run ~env:[ ("XDG_DATA_HOME", data) ] w [ "a" ] in
      check_strings "stderr"
        [ summary_line ~target:"" ~count:1 ~short:(short_op (data // "ddf")) ]
        r.err)

let test_summary_names_a_local_store_relative_to_cwd () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      T.mkdir_p (w.cwd // ".ddf");
      let r = run ~env:[] w [ "a" ] in
      check_strings "stderr"
        [
          summary_line ~target:" → .ddf" ~count:1
            ~short:(short_op (w.cwd // ".ddf"));
        ]
        r.err;
      check_string "gitignore" "*\n"
        (T.read_file (w.cwd // ".ddf" // ".gitignore")))

let missing_report arg =
  [
    "-- PATH NOT FOUND";
    "";
    Printf.sprintf "I cannot find '%s'." arg;
    "";
    "Hint: Pass -y to skip missing paths. It also skips the safety checks.";
    "";
  ]

let test_missing_path_exits_1_and_logs_a_failure () =
  with_world (fun w ->
      let r = run w [ "nope" ] in
      check_int "exit code" 1 r.code;
      check_strings "stderr" (missing_report "nope") r.err;
      match events w with
      | [ e ] ->
          check_string "kind" "discard_failed" (Events.kind_to_string e.kind);
          check_opt "src" (Some (w.cwd // "nope")) e.src;
          check_opt "detail" (Some "No such file or directory") e.detail;
          check_opt "dest" None e.dest
      | other -> Alcotest.failf "expected one event, got %d" (List.length other))

let test_missing_parent_exits_1_and_logs_a_failure_without_src () =
  with_world (fun w ->
      let r = run w [ "no/such/file" ] in
      check_int "exit code" 1 r.code;
      check_strings "stderr" (missing_report "no/such/file") r.err;
      match events w with
      | [ e ] ->
          check_opt "src" None e.src;
          check_string "kind" "discard_failed" (Events.kind_to_string e.kind)
      | other -> Alcotest.failf "expected one event, got %d" (List.length other))

let test_yolo_skips_missing_paths_silently () =
  with_world (fun w ->
      let r = run ~yolo:true w [ "nope"; "no/such/file" ] in
      check_int "exit code" 0 r.code;
      check_strings "stderr" [] r.err;
      check_strings "events" [] (kinds (events w)))

let test_partial_failure_keeps_moved_items_and_exits_1 () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      T.write_file (w.cwd // "c") "";
      let r = run w [ "a"; "nope"; "c" ] in
      check_int "exit code" 1 r.code;
      check_bool "a moved" false (T.exists (w.cwd // "a"));
      check_bool "c moved" false (T.exists (w.cwd // "c"));
      check_strings "events in argument order"
        [ "discarded"; "discard_failed"; "discarded" ]
        (kinds (events w));
      check_strings "stderr"
        (missing_report "nope"
        @ [
            summary_line ~target:(" → " ^ w.root) ~count:2
              ~short:(short_op w.root);
          ])
        r.err)

let test_a_failed_item_never_becomes_restorable () =
  with_world (fun w ->
      let r = run w [ "nope" ] in
      let items = Ledger.load r.ctx [ Store.of_root Store.Env w.root ] in
      check_int "no items" 0 (List.length items))

type guard_case = {
  name : string;
  reason : Guard.reason;
  arg : string;
  setup : world -> unit;
  bypass : bool;
}

let guard_cases =
  let nothing _ = () in
  [
    {
      name = "the current directory";
      reason = Guard.Cwd_or_ancestor;
      arg = ".";
      setup = nothing;
      bypass = true;
    };
    {
      name = "an ancestor of the current directory";
      reason = Guard.Cwd_or_ancestor;
      arg = "..";
      setup = nothing;
      bypass = false;
    };
    {
      name = "the home directory";
      reason = Guard.Home;
      arg = "../home";
      setup = nothing;
      bypass = true;
    };
    {
      name = "a top-level home directory";
      reason = Guard.Home_toplevel;
      arg = "../home/Documents";
      setup = (fun w -> T.mkdir_p (w.home // "Documents"));
      bypass = true;
    };
    {
      name = "a git repository root";
      reason = Guard.Git_root;
      arg = "repo";
      setup = (fun w -> T.mkdir_p (w.cwd // "repo" // ".git"));
      bypass = true;
    };
    {
      name = "the store root";
      reason = Guard.Store_dir;
      arg = "../store";
      setup = (fun w -> T.mkdir_p w.root);
      bypass = false;
    };
    {
      name = "a file inside the store";
      reason = Guard.Store_dir;
      arg = "../store/notes.txt";
      setup = (fun w -> T.write_file (w.root // "notes.txt") "");
      bypass = true;
    };
    {
      name = "a directory that contains a store";
      reason = Guard.Contains_store;
      arg = "proj";
      setup = (fun w -> T.mkdir_p (w.cwd // "proj" // ".ddf"));
      bypass = true;
    };
  ]

let resolved w c = Result.get_ok (Paths.resolve_src ~cwd:w.cwd c.arg)

let guard_refuses c () =
  with_world (fun w ->
      c.setup w;
      let path = resolved w c in
      let r = run w [ c.arg ] in
      check_int "exit code" 2 r.code;
      check_bool "path untouched" true (T.exists path);
      check_strings "one report" [ "-- PROTECTED PATH" ] (T.headers r.err);
      check_bool "names the reason" true
        (contains (T.prose r.err)
           (Printf.sprintf "I will not discard '%s' because %s." c.arg
              (Guard.describe c.reason)));
      let suggested = List.mem ("    ddf -y " ^ c.arg) r.err in
      (match c.reason with
      | Root | Home | Store_dir ->
          check_bool "does not suggest -y" false suggested
      | _ -> check_bool "suggests -y" true suggested);
      if c.reason = Store_dir then
        check_bool "points at purge" true (contains (T.prose r.err) "ddf purge");
      check_strings "events" [ "discard_failed" ] (kinds (events w));
      let e = List.hd (events w) in
      check_opt "detail" (Some (Guard.describe c.reason)) e.detail;
      check_opt "src" (Some path) e.src;
      check_strings "graveyard empty" [] (graveyard_entries w))

let guard_bypassed_by_yolo c () =
  with_world (fun w ->
      c.setup w;
      let path = resolved w c in
      let r = run ~yolo:true w [ c.arg ] in
      check_int "exit code" 0 r.code;
      check_bool "path moved" false (T.exists path);
      check_strings "events" [ "discarded" ] (kinds (events w)))

let test_guard_refusal_does_not_stop_the_other_items () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      T.mkdir_p (w.cwd // "repo" // ".git");
      let r = run w [ "repo"; "a" ] in
      check_int "exit code" 2 r.code;
      check_bool "a moved" false (T.exists (w.cwd // "a"));
      check_bool "repo kept" true (T.exists (w.cwd // "repo"));
      check_strings "events"
        [ "discard_failed"; "discarded" ]
        (kinds (events w)))

let prompt_lines r = List.filter (String.starts_with ~prefix:"discard '") r.err

let test_interactive_with_a_tty_skips_on_n_without_logging () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      let r = run ~interactive:true ~stdin_tty:true ~input:[ "n" ] w [ "a" ] in
      check_int "exit code" 0 r.code;
      check_bool "kept" true (T.exists (w.cwd // "a"));
      check_strings "events" [] (kinds (events w));
      check_strings "stderr is the prompt only" [ "discard 'a'? [y/N]" ] r.err)

let test_interactive_with_a_tty_moves_on_y () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      let r = run ~interactive:true ~stdin_tty:true ~input:[ "y" ] w [ "a" ] in
      check_int "exit code" 0 r.code;
      check_bool "moved" false (T.exists (w.cwd // "a"));
      check_strings "events" [ "discarded" ] (kinds (events w));
      check_strings "prompts" [ "discard 'a'? [y/N]" ] (prompt_lines r))

let test_interactive_asks_once_per_item () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      T.write_file (w.cwd // "b") "";
      let r =
        run ~interactive:true ~stdin_tty:true ~input:[ "y"; "n" ] w [ "a"; "b" ]
      in
      check_int "exit code" 0 r.code;
      check_bool "a moved" false (T.exists (w.cwd // "a"));
      check_bool "b kept" true (T.exists (w.cwd // "b"));
      check_strings "events" [ "discarded" ] (kinds (events w));
      check_strings "prompts"
        [ "discard 'a'? [y/N]"; "discard 'b'? [y/N]" ]
        (prompt_lines r))

let test_interactive_n_keeps_going_to_the_next_item () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      T.write_file (w.cwd // "b") "";
      let r =
        run ~interactive:true ~stdin_tty:true ~input:[ "n"; "y" ] w [ "a"; "b" ]
      in
      check_int "exit code" 0 r.code;
      check_bool "a kept" true (T.exists (w.cwd // "a"));
      check_bool "b moved" false (T.exists (w.cwd // "b"));
      check_strings "events" [ "discarded" ] (kinds (events w));
      check_strings "prompts"
        [ "discard 'a'? [y/N]"; "discard 'b'? [y/N]" ]
        (prompt_lines r))

let test_interactive_without_a_tty_moves_without_asking () =
  with_world (fun w ->
      T.write_file (w.cwd // "a") "";
      let r = run ~interactive:true ~stdin_tty:false ~input:[ "n" ] w [ "a" ] in
      check_int "exit code" 0 r.code;
      check_bool "moved" false (T.exists (w.cwd // "a"));
      check_strings "prompts" [] (prompt_lines r))

let test_unusable_store_exits_1_with_the_ddf_home_hint () =
  with_world (fun w ->
      T.write_file (w.tmp // "blocker") "";
      T.write_file (w.cwd // "a") "";
      let env = [ ("DDF_HOME", w.tmp // "blocker" // "store") ] in
      let r = run ~env w [ "a" ] in
      check_int "exit code" 1 r.code;
      check_bool "file untouched" true (T.exists (w.cwd // "a"));
      check_bool "names the DDF_HOME fix" true
        (List.mem "    export DDF_HOME=$PWD/.ddf" r.err))

let test_rename_failure_reports_the_error_and_removes_the_item_dir () =
  if Unix.getuid () = 0 then Alcotest.skip ()
  else
    with_world (fun w ->
        let locked = w.cwd // "locked" in
        T.write_file (locked // "f") "";
        Unix.chmod locked 0o555;
        Fun.protect
          ~finally:(fun () -> Unix.chmod locked 0o755)
          (fun () ->
            let r = run w [ "locked/f" ] in
            check_int "exit code" 1 r.code;
            check_strings "stderr"
              [
                "-- CANNOT DISCARD";
                "";
                "I could not discard 'locked/f':";
                "";
                "    Permission denied";
                "";
              ]
              r.err;
            check_bool "file kept" true (T.exists (locked // "f"));
            check_strings "graveyard empty" [] (graveyard_entries w);
            let e = List.hd (events w) in
            check_string "kind" "discard_failed" (Events.kind_to_string e.kind);
            check_opt "detail" (Some "Permission denied") e.detail))

let other_volume_candidates =
  Option.to_list (Sys.getenv_opt "DDF_TEST_OTHER_VOLUME") @ [ "/dev/shm" ]

let device path = (Unix.stat path).st_dev

let on_another_volume tmp dir =
  match Unix.stat dir with
  | _ -> device dir <> device tmp
  | exception Unix.Unix_error _ -> false

let test_cross_volume_source_fails_with_the_volume_message () =
  with_world (fun w ->
      match List.find_opt (on_another_volume w.tmp) other_volume_candidates with
      | None ->
          prerr_endline
            "skipped: no second volume (needs /dev/shm on another device)";
          Alcotest.skip ()
      | Some volume ->
          let dir = Filename.temp_dir ~temp_dir:volume "ddf-test" "" in
          Fun.protect
            ~finally:(fun () -> T.rm_rf dir)
            (fun () ->
              let file = dir // "build" in
              T.write_file file "x";
              let r = run w [ file ] in
              check_int "exit code" 1 r.code;
              check_bool "names the volume problem" true
                (contains (T.prose r.err)
                   (Printf.sprintf
                      "'%s' is on a different volume than the graveyard." file));
              check_bool "file kept" true (T.exists file);
              check_strings "graveyard empty" [] (graveyard_entries w);
              check_strings "events" [ "discard_failed" ] (kinds (events w))))

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "Discard"
    [
      ( "moving",
        [
          case "moves a file and a directory as one op with two items"
            test_moves_a_file_and_a_directory_in_one_op;
          case "records actor, cwd and command line on the event"
            test_event_carries_actor_cwd_and_command_line;
          case "makes every moved item restorable in the ledger"
            test_moved_items_are_restorable_in_the_ledger;
          case "keeps the original name under graveyard/<item_id>"
            test_graveyard_keeps_the_original_name_under_the_item_id;
          case "gives each invocation its own op, even for the same name"
            test_each_invocation_logs_its_own_op_even_for_the_same_name;
          case
            "moves the link, not its target, for a symlink with a trailing \
             slash"
            test_symlink_with_trailing_slash_moves_the_link_only;
          case "discards a file named pur as a path"
            test_file_named_like_a_subcommand_is_discarded_as_a_path;
        ] );
      ( "summary",
        [
          case "uses the plural for several items"
            test_summary_for_several_items_is_plural;
          case "uses the singular for one item"
            test_summary_for_one_item_is_singular;
          case "omits the store for the global store"
            test_summary_omits_the_store_for_the_global_store;
          case "names a local store relative to the cwd"
            test_summary_names_a_local_store_relative_to_cwd;
        ] );
      ( "missing paths",
        [
          case "exits 1 and logs discard_failed for a missing path"
            test_missing_path_exits_1_and_logs_a_failure;
          case "exits 1 and logs a failure without src for a missing parent"
            test_missing_parent_exits_1_and_logs_a_failure_without_src;
          case "skips missing paths silently with -y"
            test_yolo_skips_missing_paths_silently;
          case "keeps moved items and exits 1 when one item fails"
            test_partial_failure_keeps_moved_items_and_exits_1;
          case "never makes a failed item restorable"
            test_a_failed_item_never_becomes_restorable;
        ] );
      ( "guard",
        List.map
          (fun c -> case ("refuses " ^ c.name) (guard_refuses c))
          guard_cases
        @ List.filter_map
            (fun c ->
              if c.bypass then
                Some
                  (case
                     ("-y bypasses the guard for " ^ c.name)
                     (guard_bypassed_by_yolo c))
              else None)
            guard_cases
        @ [
            case "still discards the other items when one is refused"
              test_guard_refusal_does_not_stop_the_other_items;
          ] );
      ( "interactive",
        [
          case "skips on n without logging when stdin is a TTY"
            test_interactive_with_a_tty_skips_on_n_without_logging;
          case "moves on y when stdin is a TTY"
            test_interactive_with_a_tty_moves_on_y;
          case "asks once per item" test_interactive_asks_once_per_item;
          case "n on one item still asks about the next"
            test_interactive_n_keeps_going_to_the_next_item;
          case "moves without asking when stdin is not a TTY"
            test_interactive_without_a_tty_moves_without_asking;
        ] );
      ( "failures",
        [
          case "exits 1 with the DDF_HOME hint when the store is unusable"
            test_unusable_store_exits_1_with_the_ddf_home_hint;
          case "reports the error and removes the item dir when rename fails"
            test_rename_failure_reports_the_error_and_removes_the_item_dir;
          case "fails with the volume message for a cross-volume source"
            test_cross_volume_source_fails_with_the_volume_message;
        ] );
    ]
