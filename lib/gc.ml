let retention = 3. *. 24. *. 60. *. 60.
let gc_interval = 24. *. 60. *. 60.
let ( let* ) = Result.bind

let attempt f =
  try Ok (f ())
  with Unix.Unix_error (e, _, arg) ->
    Error
      (if arg = "" then Unix.error_message e
       else Printf.sprintf "%s: %s" arg (Unix.error_message e))

let append db draft =
  try Events.append db draft with Failure msg | Sqlite3.Error msg -> Error msg

let vanished = function Unix.ENOENT | Unix.ENOTDIR -> true | _ -> false

let tolerate_vanished f =
  try f () with Unix.Unix_error (e, _, _) when vanished e -> ()

let list_dir path =
  let dir = Unix.opendir path in
  Fun.protect
    ~finally:(fun () -> Unix.closedir dir)
    (fun () ->
      let rec collect acc =
        match Unix.readdir dir with
        | exception End_of_file -> acc
        | "." | ".." -> collect acc
        | name -> collect (name :: acc)
      in
      collect [])

let rec remove_tree path =
  match Unix.lstat path with
  | exception Unix.Unix_error (e, _, _) when vanished e -> ()
  | { st_kind = S_DIR; st_perm; _ } ->
      tolerate_vanished (fun () ->
          if st_perm land 0o700 <> 0o700 then Unix.chmod path (st_perm lor 0o700);
          List.iter
            (fun name -> remove_tree (Filename.concat path name))
            (list_dir path);
          Unix.rmdir path)
  | _ -> tolerate_vanished (fun () -> Unix.unlink path)

let purging_dir (store : Store.t) = Filename.concat store.graveyard ".purging"

let ensure_purging_dir store =
  let dir = purging_dir store in
  let* () =
    attempt (fun () ->
        try Unix.mkdir dir 0o700
        with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  match (Unix.lstat dir).st_kind with
  | S_DIR -> Ok dir
  | _ -> Error (dir ^ ": not a directory")
  | exception Unix.Unix_error (e, _, _) ->
      Error (Printf.sprintf "%s: %s" dir (Unix.error_message e))

let claim (store : Store.t) id =
  let* purging = ensure_purging_dir store in
  let from = Filename.concat store.graveyard id in
  let into = Filename.concat purging id in
  let* () = attempt (fun () -> Unix.rename from into) in
  Ok (from, into)

let check_dest (item : Ledger.item) =
  let graveyard = item.store.graveyard in
  let dir = Filename.concat graveyard (Ids.to_string item.item_id) in
  let base = Filename.basename item.dest in
  if
    base <> "." && base <> ".."
    && item.dest = Filename.concat dir base
    && Paths.is_under ~root:graveyard item.dest
  then Ok ()
  else
    Error
      (Printf.sprintf "%s is outside the graveyard at %s, so I left it alone"
         item.dest graveyard)

let purged_event (ctx : Ctx.t) ~op_id ~item_id ~src ~dest ~detail : Events.draft
    =
  {
    ts = ctx.now ();
    op_id;
    item_id = Some item_id;
    kind = Purged;
    src;
    dest = Some dest;
    actor = Ctx.actor ctx;
    cwd = ctx.cwd;
    argv = Ctx.command_line ctx;
    detail;
  }

let purge_claimed ctx db store ~op_id ~item_id ~src ~dest ~detail =
  let* from, into = claim store (Ids.to_string item_id) in
  match append db (purged_event ctx ~op_id ~item_id ~src ~dest ~detail) with
  | Error msg ->
      (try Unix.rename into from with Unix.Unix_error _ -> ());
      Error ("could not record the purge: " ^ msg)
  | Ok () -> attempt (fun () -> remove_tree into)

let purge_in ctx db ~op_id (item : Ledger.item) =
  let* () = check_dest item in
  purge_claimed ctx db item.store ~op_id ~item_id:item.item_id
    ~src:(Some item.src) ~dest:item.dest ~detail:None

let purge_items ctx items =
  let op_id = Ids.generate () in
  let dbs = Hashtbl.create 4 in
  let db_for (store : Store.t) =
    match Hashtbl.find_opt dbs store.root with
    | Some opened -> opened
    | None ->
        let opened = Events.open_db store.db in
        Hashtbl.add dbs store.root opened;
        opened
  in
  Fun.protect
    ~finally:(fun () ->
      Hashtbl.iter (fun _ opened -> Result.iter Events.close opened) dbs)
    (fun () ->
      List.map
        (fun (item : Ledger.item) ->
          ( item,
            let* db = db_for item.store in
            purge_in ctx db ~op_id item ))
        items)

let clear_purging store =
  let dir = purging_dir store in
  match Unix.lstat dir with
  | exception Unix.Unix_error (e, _, _) when vanished e -> []
  | exception Unix.Unix_error (e, _, _) ->
      [ Printf.sprintf "%s: %s" dir (Unix.error_message e) ]
  | { st_kind = S_DIR; _ } -> (
      match
        attempt (fun () ->
            List.filter_map
              (fun name ->
                match
                  attempt (fun () -> remove_tree (Filename.concat dir name))
                with
                | Ok () -> None
                | Error msg -> Some msg)
              (list_dir dir))
      with
      | Ok failures -> failures
      | Error msg -> [ msg ])
  | _ -> [ dir ^ ": not a directory" ]

let discarded_ids events =
  let seen = Hashtbl.create 64 in
  List.iter
    (fun (e : Events.t) ->
      match (e.event.kind, e.event.item_id) with
      | Discarded, Some id -> Hashtbl.replace seen id ()
      | _ -> ())
    events;
  seen

let expired_orphans (ctx : Ctx.t) (store : Store.t) known =
  let now = ctx.now () in
  match list_dir store.graveyard with
  | exception Unix.Unix_error _ -> []
  | names ->
      List.filter_map
        (fun name ->
          match Ids.of_string name with
          | Some id when not (Hashtbl.mem known id) -> (
              match Unix.lstat (Filename.concat store.graveyard name) with
              | { st_kind = S_DIR; st_ctime; _ }
                when now -. st_ctime >= retention ->
                  Some id
              | _ -> None
              | exception Unix.Unix_error _ -> None)
          | _ -> None)
        names

let purge_orphan ctx db (store : Store.t) ~op_id id =
  let dest = Filename.concat store.graveyard (Ids.to_string id) in
  purge_claimed ctx db store ~op_id ~item_id:id ~src:None ~dest
    ~detail:(Some "orphan")

let gc_ran_event (ctx : Ctx.t) ~op_id : Events.draft =
  {
    ts = ctx.now ();
    op_id;
    item_id = None;
    kind = Gc_ran;
    src = None;
    dest = None;
    actor = Ctx.actor ctx;
    cwd = ctx.cwd;
    argv = Ctx.command_line ctx;
    detail = None;
  }

let is_due (ctx : Ctx.t) (item : Ledger.item) =
  item.status = Restorable && ctx.now () -. item.discarded_at >= retention

let gc_pass ctx (store : Store.t) db =
  let op_id = Ids.generate () in
  let known = discarded_ids (Events.all db) in
  let failures = ref (clear_purging store) in
  let purged = ref 0 in
  let record label = function
    | Ok () -> incr purged
    | Error msg -> failures := Printf.sprintf "%s: %s" label msg :: !failures
  in
  Ledger.load ctx [ store ]
  |> List.filter (is_due ctx)
  |> List.iter (fun (item : Ledger.item) ->
         record item.dest (purge_in ctx db ~op_id item));
  expired_orphans ctx store known
  |> List.iter (fun id ->
         record (Ids.to_string id) (purge_orphan ctx db store ~op_id id));
  (match append db (gc_ran_event ctx ~op_id) with
  | Ok () -> ()
  | Error msg ->
      failures := ("could not record the gc run: " ^ msg) :: !failures);
  match List.rev !failures with
  | [] -> Ok !purged
  | failed ->
      Error
        (Printf.sprintf "purged %d, %d failed: %s" !purged (List.length failed)
           (String.concat "; " failed))

let with_gc_lock (store : Store.t) f =
  let path = Filename.concat store.graveyard ".gc.lock" in
  let* fd =
    attempt (fun () -> Unix.openfile path [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600)
  in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      match Unix.lockf fd F_TLOCK 0 with
      | () -> f ()
      | exception Unix.Unix_error ((EAGAIN | EACCES | EWOULDBLOCK), _, _) ->
          Ok 0
      | exception Unix.Unix_error (e, _, _) ->
          Error (Printf.sprintf "%s: %s" path (Unix.error_message e)))

let run_expired ctx (store : Store.t) =
  match Unix.lstat store.graveyard with
  | exception Unix.Unix_error (e, _, _) when vanished e -> Ok 0
  | _ ->
      with_gc_lock store (fun () ->
          match Events.with_db store.db (gc_pass ctx store) with
          | Ok result -> result
          | Error msg -> Error msg)

let is_due_for_gc (ctx : Ctx.t) (store : Store.t) =
  (not (Sys.file_exists store.db))
  ||
  match Events.with_db store.db Events.last_gc with
  | Ok (Some ts) -> ctx.now () -. ts >= gc_interval
  | Ok None | Error _ -> true

let environment_with_home root =
  let others =
    Unix.environment () |> Array.to_list
    |> List.filter (fun entry ->
           not (String.starts_with ~prefix:"DDF_HOME=" entry))
  in
  Array.of_list (("DDF_HOME=" ^ root) :: others)

let rec reap pid =
  match Unix.waitpid [] pid with
  | _ -> ()
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> reap pid

let spawn_detached ~exe ~argv ~env =
  let null = Unix.openfile "/dev/null" [ O_RDWR; O_CLOEXEC ] 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close null)
    (fun () ->
      match Unix.fork () with
      | 0 ->
          (try
             ignore (Unix.setsid ());
             if Unix.fork () = 0 then (
               (try
                  Unix.dup2 ~cloexec:false null Unix.stdin;
                  Unix.dup2 ~cloexec:false null Unix.stdout;
                  Unix.dup2 ~cloexec:false null Unix.stderr;
                  Unix.execve exe argv env
                with _ -> ());
               Unix._exit 127)
           with _ -> ());
          Unix._exit 0
      | pid -> reap pid)

let maybe_spawn (ctx : Ctx.t) (store : Store.t) =
  try
    if is_due_for_gc ctx store then
      spawn_detached ~exe:ctx.self_exe
        ~argv:[| ctx.self_exe; "purge"; "--expired"; "--quiet" |]
        ~env:(environment_with_home store.root)
  with _ -> ()
