open! Import

type exec = string -> (unit, string) result

let ( let* ) = Result.bind

(* Today's behavior, moved here unchanged from Events. *)
let savepoint exec name f =
  let* () = exec ("SAVEPOINT " ^ name) in
  match f () with
  | Ok _ as ok ->
      let* () = exec ("RELEASE " ^ name) in
      ok
  | Error _ as error ->
      ignore (exec ("ROLLBACK TO " ^ name));
      ignore (exec ("RELEASE " ^ name));
      error

let immediate exec f =
  let* () = exec "BEGIN IMMEDIATE" in
  match f () with
  | Ok _ as ok ->
      let* () = exec "COMMIT" in
      ok
  | Error _ as error ->
      ignore (exec "ROLLBACK");
      error
  | exception e ->
      ignore (exec "ROLLBACK");
      raise e
