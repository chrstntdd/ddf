(** Error reports in the style of the Elm compiler: a [-- TITLE] line, then
    short paragraphs and indented snippets, then a blank line. The text names
    the path or target, so the title line carries only the kind of problem. *)

type block =
  | Text of string
  | Indented of string list
      (** Lines shown 4 spaces in, such as a command to run or an OS error. *)

type t = { title : string; body : block list }

val make : string -> block list -> t

val render : t -> string list
(** [-- TITLE], a blank line, the blocks separated by blank lines, and a
    trailing blank line. [Text] wraps at 80 columns; [Indented] lines never
    wrap. *)

val print : Ctx.t -> t -> unit
(** Writes [render] to [ctx.err]. *)

val no_match : string -> t
(** A restore or purge target that matches nothing. *)

val ambiguous : string -> string list -> t
(** A target that matches several candidates, one rendered line each. *)

val shell_word : string -> string
(** The argument as typed into a shell: unchanged when it is safe bare, quoted
    otherwise. *)
