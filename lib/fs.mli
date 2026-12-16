val rename_noreplace : string -> string -> unit
(** [rename_noreplace src dst] moves [src] to [dst] in one step, and fails with
    [Unix.Unix_error (EEXIST, _, _)] when anything is at [dst], an empty
    directory included. Plain [rename(2)] would replace it. Fails with [ENOENT]
    for a path that contains a NUL byte, as the [Unix] functions do. *)
