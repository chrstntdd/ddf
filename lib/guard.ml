open! Import

type reason =
  | Root
  | Home
  | Cwd_or_ancestor
  | Home_toplevel
  | Git_root
  | Store_dir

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

let spellings path =
  let real =
    match Paths.realpath path with
    | real -> [ real ]
    | exception Unix.Unix_error _ -> []
  in
  Option.to_list (Paths.of_string (Paths.strip_trailing_slashes path)) @ real

let check ~home ~cwd ~(store : Store.t) path =
  let homes = spellings home in
  let store_roots = spellings (Paths.to_string store.root) in
  let under root candidate = Paths.is_under ~root candidate in
  let rules =
    [
      (Root, fun () -> Paths.equal path Paths.root);
      (Home, fun () -> List.exists (Paths.equal path) homes);
      (Cwd_or_ancestor, fun () -> under path cwd);
      ( Home_toplevel,
        fun () ->
          List.exists
            (fun home ->
              List.exists
                (fun name -> Paths.equal path (Paths.child home name))
                home_toplevel_names)
            homes );
      ( Git_root,
        fun () ->
          let path = Paths.to_string path in
          Fs.is_dir path && Fs.exists (Filename.concat path ".git") );
      ( Store_dir,
        fun () -> List.exists (fun root -> under root path) store_roots );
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
  | Store_dir -> "it is inside a ddf store"
