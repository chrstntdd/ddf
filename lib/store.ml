open! Import

type kind = Env | Global
type t = { kind : kind; root : string; db : string; graveyard : string }

(* Every path ddf records under the store starts with [root], and purge checks
   a recorded path against it by string, so one store must have one spelling:
   [realpath] when the root exists, else its deepest existing ancestor's. *)
let canonical root =
  match Unix.realpath root with
  | real -> real
  | exception Unix.Unix_error _ -> Paths.resolve_lenient ~cwd:"/" root

let of_root kind root =
  let root = canonical root in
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
        String.equal name "Darwin")

let global_root (ctx : Ctx.t) =
  match non_empty (Env.get ctx Env.xdg_data_home) with
  | Some xdg -> Filename.concat xdg "ddf"
  | None ->
      let data =
        if Lazy.force is_macos then
          Filename.concat ctx.home "Library/Application Support"
        else Filename.concat ctx.home ".local/share"
      in
      Filename.concat data "ddf"

let resolve (ctx : Ctx.t) =
  match non_empty (Env.get ctx Env.ddf_home) with
  | Some root when Filename.is_relative root ->
      of_root Env (Filename.concat ctx.cwd root)
  | Some root -> of_root Env root
  | None -> of_root Global (global_root ctx)

let rec mkdir_p dir =
  try Unix.mkdir dir 0o700 with
  | Unix.Unix_error (Unix.EEXIST, _, _) when Sys.is_directory dir -> ()
  | Unix.Unix_error (Unix.ENOENT, _, _) ->
      mkdir_p (Filename.dirname dir);
      mkdir_p dir

let ensure store =
  try
    mkdir_p store.graveyard;
    Unix.access store.graveyard [ W_OK; X_OK ];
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
               (Printf.sprintf
                  "Hint: Point %s at a writable directory on the same volume \
                   as your files:"
                  Env.ddf_home.name);
             Indented [ Printf.sprintf "export %s=$PWD/.ddf" Env.ddf_home.name ];
           ])

let label store =
  match store.kind with Global -> None | Env -> Some store.root
