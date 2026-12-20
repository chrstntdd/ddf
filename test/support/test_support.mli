val with_tmp_dir : (string -> 'a) -> 'a
(** Runs the function with a fresh directory (a realpath) and removes the
    directory afterward, also when the function raises. *)

val rm_rf : string -> unit
(** Removes a tree without following symlinks. Missing paths are fine. *)

val mkdir_p : string -> unit

val write_file : string -> string -> unit
(** Creates parent directories as needed. *)

val read_file : string -> string

val exists : string -> bool
(** [lstat]-based, so a dangling symlink exists. *)

val path : string -> Ddf.Paths.t
(** Raises [Invalid_argument] unless the string is absolute and normalized. *)

type io = { out : Buffer.t; err : Buffer.t }

val contains : sub:string -> string -> bool

val prose : string list -> string
(** The non-empty lines joined by spaces, which undoes report wrapping. *)

val headers : string list -> string list
(** The title line of each report in [lines]. *)

val lines : Buffer.t -> string list
(** The buffer split into lines, without the trailing empty line. *)

val ctx :
  ?env:(string * string) list ->
  ?now:float ->
  ?stdin_tty:bool ->
  ?stdout_tty:bool ->
  ?input:string list ->
  ?argv:string list ->
  ?self_exe:string ->
  cwd:string ->
  home:string ->
  unit ->
  Ddf.Ctx.t * io
(** A fake context. [env] is the only environment: nothing leaks from the real
    process. [now] defaults to 1_700_000_000. [input] feeds [read_line] one line
    per call, then [None]. [argv] defaults to [["ddf"]]. *)

val id_gen : Ddf.Ids.t QCheck2.Gen.t
(** Valid IDs whose first 8 characters come from a two-letter alphabet, so that
    generated IDs often share prefixes of 4 or more characters. *)

val run : string -> unit Alcotest.test list -> unit
(** [Alcotest.run] that prints nothing when every test passes. On a failure it
    prints Alcotest's report and the qcheck seed, then exits 1. *)

val qcheck :
  ?count:int ->
  string ->
  'a QCheck2.Gen.t ->
  ?print:('a -> string) ->
  ('a -> bool) ->
  unit Alcotest.test_case

(** {1 Tree fixtures} *)

type tree =
  | File of string * string  (** name, contents *)
  | Dir of string * tree list
  | Link of string * string  (** name, target *)

val build : string -> tree list -> unit
(** Creates each tree under the directory, which must exist. *)

val snapshot : string -> string list
(** Every entry under the directory, sorted, one line each: [d rel],
    [f rel = contents] or [l rel -> target]. Symlinks are not followed. Two
    snapshots are equal exactly when the trees match. *)

val pp_tree : tree list -> string
