type kind = Env | Local | Global
type t = { kind : kind; root : string; db : string; graveyard : string }

let of_root kind root =
  {
    kind;
    root;
    db = Filename.concat root "ddf.db";
    graveyard = Filename.concat root "graveyard";
  }

let non_empty = function Some "" | None -> None | Some s -> Some s

let is_macos =
  lazy
    (match Unix.open_process_args_in "uname" [| "uname"; "-s" |] with
    | exception Unix.Unix_error _ -> false
    | ic ->
        let name = String.trim (In_channel.input_all ic) in
        ignore (Unix.close_process_in ic);
        name = "Darwin")

let global_root (ctx : Ctx.t) =
  match non_empty (ctx.getenv "XDG_DATA_HOME") with
  | Some xdg -> Filename.concat xdg "ddf"
  | None ->
      let data =
        if Lazy.force is_macos then
          Filename.concat ctx.home "Library/Application Support"
        else Filename.concat ctx.home ".local/share"
      in
      Filename.concat data "ddf"

let is_dir path =
  match Unix.lstat path with
  | { st_kind = S_DIR; _ } -> true
  | _ -> false
  | exception Unix.Unix_error _ -> false

let find_local (ctx : Ctx.t) =
  match Unix.stat ctx.cwd with
  | exception Unix.Unix_error _ -> None
  | { st_dev = dev; _ } ->
      let same_volume dir =
        match Unix.stat dir with
        | { st_dev; _ } -> st_dev = dev
        | exception Unix.Unix_error _ -> false
      in
      let rec walk dir =
        let candidate = Filename.concat dir ".ddf" in
        if is_dir candidate then Some (of_root Local candidate)
        else
          let parent = Filename.dirname dir in
          if parent = dir || not (same_volume parent) then None else walk parent
      in
      walk ctx.cwd

let env_store (ctx : Ctx.t) =
  Option.map (of_root Env) (non_empty (ctx.getenv "DDF_HOME"))

let global_store ctx = of_root Global (global_root ctx)

let resolve ctx =
  match List.find_map (fun source -> source ctx) [ env_store; find_local ] with
  | Some store -> store
  | None -> global_store ctx

let same_dir a b =
  a.root = b.root
  ||
  match (Unix.stat a.root, Unix.stat b.root) with
  | sa, sb -> sa.st_dev = sb.st_dev && sa.st_ino = sb.st_ino
  | exception Unix.Unix_error _ -> false

let readable ctx =
  match env_store ctx with
  | Some store -> [ store ]
  | None ->
      Option.to_list (find_local ctx) @ [ global_store ctx ]
      |> List.fold_left
           (fun kept store ->
             if List.exists (same_dir store) kept then kept
             else kept @ [ store ])
           []

let rec mkdir_p dir =
  try Unix.mkdir dir 0o700 with
  | Unix.Unix_error (Unix.EEXIST, _, _) when Sys.is_directory dir -> ()
  | Unix.Unix_error (Unix.ENOENT, _, _) ->
      mkdir_p (Filename.dirname dir);
      mkdir_p dir

let write_gitignore_if_missing root =
  let path = Filename.concat root ".gitignore" in
  match Unix.openfile path [ O_WRONLY; O_CREAT; O_EXCL ] 0o644 with
  | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  | fd ->
      let oc = Unix.out_channel_of_descr fd in
      Fun.protect
        ~finally:(fun () -> close_out_noerr oc)
        (fun () -> output_string oc "*\n")

let ensure store =
  try
    mkdir_p store.graveyard;
    Unix.access store.graveyard [ W_OK; X_OK ];
    if store.kind = Local then write_gitignore_if_missing store.root;
    Ok ()
  with Unix.Unix_error (err, _, _) ->
    Error
      (Report.make "GRAVEYARD NOT WRITABLE"
         Report.
           [
             Text
               (Printf.sprintf "I cannot write to the graveyard at %s:"
                  store.root);
             Indented [ Unix.error_message err ];
             Text
               "Hint: Point DDF_HOME at a writable directory on the same \
                volume as your files:";
             Indented [ "export DDF_HOME=$PWD/.ddf" ];
           ])

let label store = match store.kind with Global -> None | _ -> Some store.root
