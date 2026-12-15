type reason =
  | Root
  | Home
  | Cwd_or_ancestor
  | Home_toplevel
  | Git_root
  | Store_dir
  | Contains_store

let home_toplevel_names =
  [
    "Desktop";
    "Documents";
    "Downloads";
    "Library";
    "Movies";
    "Music";
    "Pictures";
    "Public";
    "Applications";
    ".ssh";
    ".config";
    ".local";
  ]

let is_dir path =
  match Unix.lstat path with
  | { st_kind = S_DIR; _ } -> true
  | _ -> false
  | exception Unix.Unix_error _ -> false

let exists path =
  match Unix.lstat path with _ -> true | exception Unix.Unix_error _ -> false

let real path = try Unix.realpath path with Unix.Unix_error _ -> path
let spellings path = List.sort_uniq String.compare [ path; real path ]

let check ~home ~cwd ~stores path =
  let homes = spellings home in
  let store_roots = List.concat_map (fun s -> spellings s.Store.root) stores in
  let under root candidate = Paths.is_under ~root candidate in
  let rules =
    [
      (Root, fun () -> path = "/");
      (Home, fun () -> List.mem path homes);
      (Cwd_or_ancestor, fun () -> under path cwd);
      ( Home_toplevel,
        fun () ->
          List.exists
            (fun home ->
              List.exists
                (fun name -> path = Filename.concat home name)
                home_toplevel_names)
            homes );
      (Git_root, fun () -> is_dir path && exists (Filename.concat path ".git"));
      ( Store_dir,
        fun () -> List.exists (fun root -> under root path) store_roots );
      ( Contains_store,
        fun () ->
          (is_dir path && is_dir (Filename.concat path ".ddf"))
          || List.exists (fun root -> under path root) store_roots );
    ]
  in
  List.find_map
    (fun (reason, applies) -> if applies () then Some reason else None)
    rules

let describe = function
  | Root -> "it is the filesystem root"
  | Home -> "it is your home directory"
  | Cwd_or_ancestor -> "it contains the current directory"
  | Home_toplevel -> "it is a top-level home directory"
  | Git_root -> "it is a git repository root"
  | Store_dir -> "it is a ddf store; use `ddf purge`"
  | Contains_store -> "it contains a ddf store"
