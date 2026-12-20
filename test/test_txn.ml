(* A transaction scope must never leave the connection inside a transaction,
   whatever fails: the body, the commit, or the cleanup itself. The fake
   connection tracks nesting depth the way SQLite does: a failed statement
   changes nothing, ROLLBACK TO keeps the savepoint open, ROLLBACK ends
   everything. *)

open Ddf

type fake = {
  mutable depth : int;
  mutable log : string list;
  fail : string -> bool;
}

let fake ?(fail = fun _ -> false) () = { depth = 0; log = []; fail }

let exec t sql =
  t.log <- sql :: t.log;
  if t.fail sql then Error ("injected failure: " ^ sql)
  else (
    (match String.split_on_char ' ' sql with
    | "SAVEPOINT" :: _ | "BEGIN" :: _ -> t.depth <- t.depth + 1
    | [ "RELEASE"; _ ] | [ "COMMIT" ] -> t.depth <- t.depth - 1
    | [ "ROLLBACK" ] -> t.depth <- 0
    | _ -> ());
    Ok ())

(* Fails [sql] the first [times] times it runs. *)
let failing ~times sql =
  let left = ref times in
  fun s ->
    if String.equal s sql && !left > 0 then (
      decr left;
      true)
    else false

let check_depth t = Alcotest.(check int) "transaction depth after" 0 t.depth
let check_result = Alcotest.(check (result int string))
let is_error = function Ok _ -> false | Error _ -> true
let body_ok () = Ok 7
let body_error () = Error "body failed"

exception Boom

let savepoint t f = Txn.savepoint (exec t) "s" f
let immediate t f = Txn.immediate (exec t) f

let test_savepoint_ok () =
  let t = fake () in
  check_result "result" (Ok 7) (savepoint t body_ok);
  check_depth t

let test_savepoint_body_error () =
  let t = fake () in
  check_result "result" (Error "body failed") (savepoint t body_error);
  check_depth t

let test_savepoint_body_raises () =
  let t = fake () in
  Alcotest.check_raises "raises" Boom (fun () ->
      ignore (savepoint t (fun () -> raise Boom)));
  check_depth t

let test_savepoint_release_fails_once () =
  let t = fake ~fail:(failing ~times:1 "RELEASE s") () in
  Alcotest.(check bool) "error" true (is_error (savepoint t body_ok));
  check_depth t

let test_savepoint_release_always_fails () =
  let t = fake ~fail:(String.equal "RELEASE s") () in
  Alcotest.(check bool) "error" true (is_error (savepoint t body_ok));
  check_depth t

let test_savepoint_fails_to_open () =
  let t = fake ~fail:(String.equal "SAVEPOINT s") () in
  let ran = ref false in
  Alcotest.(check bool)
    "error" true
    (is_error
       (savepoint t (fun () ->
            ran := true;
            Ok 1)));
  Alcotest.(check bool) "body not run" false !ran;
  check_depth t

let test_immediate_ok () =
  let t = fake () in
  check_result "result" (Ok 7) (immediate t body_ok);
  check_depth t

let test_immediate_body_error () =
  let t = fake () in
  check_result "result" (Error "body failed") (immediate t body_error);
  check_depth t

let test_immediate_body_raises () =
  let t = fake () in
  Alcotest.check_raises "raises" Boom (fun () ->
      ignore (immediate t (fun () -> raise Boom)));
  check_depth t

let test_immediate_commit_fails () =
  let t = fake ~fail:(String.equal "COMMIT") () in
  Alcotest.(check bool) "error" true (is_error (immediate t body_ok));
  check_depth t

(* A savepoint that fails inside a transaction undoes only its own work: the
   enclosing transaction stays open for its owner to commit. *)
let test_failed_inner_savepoint_keeps_outer_open () =
  let t = fake ~fail:(failing ~times:1 "RELEASE s") () in
  let inner_depth = ref (-1) in
  check_result "outer result" (Ok 1)
    (immediate t (fun () ->
         ignore (savepoint t body_ok);
         inner_depth := t.depth;
         Ok 1));
  Alcotest.(check int) "outer still open after the inner failure" 1 !inner_depth;
  check_depth t

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Test_support.run "Txn"
    [
      ( "savepoint",
        [
          case "releases after Ok" test_savepoint_ok;
          case "rolls back after Error" test_savepoint_body_error;
          case "rolls back when the body raises" test_savepoint_body_raises;
          case "rolls back when the release fails once"
            test_savepoint_release_fails_once;
          case "ends the transaction when every release fails"
            test_savepoint_release_always_fails;
          case "skips the body when the savepoint cannot open"
            test_savepoint_fails_to_open;
        ] );
      ( "immediate",
        [
          case "commits after Ok" test_immediate_ok;
          case "rolls back after Error" test_immediate_body_error;
          case "rolls back when the body raises" test_immediate_body_raises;
          case "rolls back when the commit fails" test_immediate_commit_fails;
        ] );
      ( "nesting",
        [
          case "a failed inner savepoint keeps the outer transaction open"
            test_failed_inner_savepoint_keeps_outer_open;
        ] );
    ]
