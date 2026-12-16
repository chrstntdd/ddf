external is_macos : unit -> bool = "ddf_is_macos"
[@@noalloc]
(** Whether ddf was compiled for macOS. Decided by the C compiler, so it costs
    no process and no system call. *)
