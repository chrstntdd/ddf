open! Import

type 'e exec = string -> (unit, 'e) result

let ( let* ) = Result.bind

let savepoint exec name f =
  let* () = exec ("SAVEPOINT " ^ name) in
  let undo () =
    match
      Result.bind
        (exec ("ROLLBACK TO " ^ name))
        (fun () -> exec ("RELEASE " ^ name))
    with
    | Ok () -> ()
    | Error _ -> ignore (exec "ROLLBACK")
  in
  match f () with
  | exception e ->
      undo ();
      raise e
  | Error _ as error ->
      undo ();
      error
  | Ok _ as ok -> (
      match exec ("RELEASE " ^ name) with
      | Ok () -> ok
      | Error e ->
          undo ();
          Error e)

let immediate exec f =
  let* () = exec "BEGIN IMMEDIATE" in
  let rollback () = ignore (exec "ROLLBACK") in
  match f () with
  | exception e ->
      rollback ();
      raise e
  | Error _ as error ->
      rollback ();
      error
  | Ok _ as ok -> (
      match exec "COMMIT" with
      | Ok () -> ok
      | Error e ->
          rollback ();
          Error e)
