(** A ddf command line as a value. [Cli.parse] turns argv into one, and every
    hint or summary that suggests a ddf command renders one, so a suggestion
    always parses back to the command it names. *)

type t =
  | Discard of { force : bool; paths : string list }
  | Undo of { targets : string list }
  | List of { anywhere : bool }
  | Purge of { yes : bool; anywhere : bool; targets : string list }

val subcommands : string list
(** The subcommand words. Any other first argument is a path to discard. *)

val render : t -> string list
(** The argv words, ["ddf"] first. Inserts [--] before positional arguments that
    would otherwise read as a flag or a subcommand. *)

val to_shell : t -> string
(** [render] joined with spaces, each word quoted with [shell_word]. *)

val shell_word : string -> string
(** The argument as typed into a shell: unchanged when it is safe bare, quoted
    otherwise. *)
