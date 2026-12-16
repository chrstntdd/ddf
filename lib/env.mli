(** Every environment variable ddf reads. Read one only through [get], so this
    list is the whole set and [--help] cannot miss one. *)

type visibility =
  | Documented  (** shown in [--help] *)
  | Platform  (** a platform convention ddf honours, not a ddf setting *)
  | Internal  (** set only by ddf itself; users never set it *)

type t = private { name : string; doc : string; visibility : visibility }

val ddf_home : t
val xdg_data_home : t

val ddf_gc : t
(** Set to [1] in the environment of the detached GC process. *)

val all : t list

val documented : t list
(** The [Documented] variables, for [--help]. *)

val user_facing : t list
(** The [Documented] and [Platform] variables, which user docs may name. *)

val get : Ctx.t -> t -> string option
