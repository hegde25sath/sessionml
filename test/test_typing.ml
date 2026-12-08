open Sessionml
open Syntax
open Typing

let test name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit
  (fun () -> f())

let identity : func = {
  name = "identity";
  param = "x";
  param_ty = TInt;
  return_ty = TInt;
  body = Var "x";
}

let ordinary_tests = [
  test "integer literal" (fun () ->
    typecheck (Int 42) = Ok TInt);

  test "boolean literal" (fun () ->
    typecheck (Bool true) = Ok TBool);

  test "string literal" (fun () ->
    typecheck (String "hello") = Ok TString);

  test "unit literal" (fun () ->
    typecheck Unit = Ok TUnit);

  test "unbound variable" (fun () ->
    typecheck (Var "x") =
      Error (Unbound_var "x"));

  test "let binding" (fun () ->
    typecheck (Let ("x", Int 42, Var "x")) =
      Ok TInt);

  test "lexical shadowing" (fun () ->
    let e =
      Let ("x", Int 42,
        Let ("x", Bool true,
          Var "x"))
    in
    typecheck e = Ok TBool);

  test "lexical scope" (fun () ->
    let e =
      Pair (
        Let ("x", Int 42, Var "x"),
        Var "x"
      )
    in
    typecheck e = Error (Unbound_var "x"));

  test "pair" (fun () ->
    typecheck (Pair (Int 42, Bool true)) =
      Ok (TPair (TInt, TBool)));

  test "pair destructuring" (fun () ->
    let e =
      LetPair ("x", "y",
        Pair (Int 42, Bool true),
        Var "y")
    in
    typecheck e = Ok TBool);

  test "invalid pair destructuring" (fun () ->
    let e = LetPair ("x", "y", Int 42, Var "x") in
    typecheck e = Error (Expected_pair TInt));

  test "valid conditional" (fun () ->
    typecheck (If (Bool true, Int 1, Int 2)) =
      Ok TInt);

  test "non-boolean condition" (fun () ->
    typecheck (If (Int 0, Int 1, Int 2)) =
      Error (Type_mismatch (TBool, TInt)));

  test "incompatible branches" (fun () ->
    typecheck (If (Bool true, Int 1, Bool false)) =
      Error (Type_mismatch (TInt, TBool)));

  test "function definition" (fun () ->
    check_func [identity] identity = Ok ());

  test "function application" (fun () ->
    typecheck ~functions:[identity]
      (Call ("identity", Int 42)) = Ok TInt);

  test "incorrect argument type" (fun () ->
    typecheck ~functions:[identity]
      (Call ("identity", Bool true)) =
        Error (Type_mismatch (TInt, TBool)));

  test "unknown func" (fun () ->
    typecheck (Call ("f", Unit)) =
      Error (Unknown_func "f"));

  test "incorrect return type" (fun () ->
    let f = { identity with body = Bool true } in
    check_func [f] f =
      Error (Type_mismatch (TInt, TBool)));

  QCheck.Test.make ~name:"let preserves integer type" ~count:200 QCheck.int
    (fun n ->
      typecheck (Let ("x", Int n, Var "x")) =
        Ok TInt);
]

let send_int =
  Session_type.(Send (Int, End))

let recv_int =
  Session_type.(Recv (Int, End))

let send_env = [
  "c", TEndpoint send_int
]

let recv_env = [
  "c", TEndpoint recv_int
]

let end_env = [
  "c", TEndpoint Session_type.End
]

let session_tests = [
  test "send advances protocol" (fun () ->
    typecheck ~env:send_env
      (Send (Var "c", Int 42)) =
        Ok (TEndpoint Session_type.End));

  test "send incorrect payload" (fun () ->
    typecheck ~env:send_env
      (Send (Var "c", Bool true)) =
        Error (Type_mismatch (TInt, TBool)));

  test "send on receiving endpoint" (fun () ->
    typecheck ~env:recv_env
      (Send (Var "c", Int 42)) =
        Error (Invalid_op ("send", recv_int)));

  test "send on non-endpoint" (fun () ->
    typecheck (Send (Int 0, Int 42)) =
      Error (Expected_endpoint TInt));

  test "receive advances protocol" (fun () ->
    typecheck ~env:recv_env
      (Receive (Var "c")) =
        Ok (TPair (
          TInt,
          TEndpoint Session_type.End
        )));

  test "receive on sending endpoint" (fun () ->
    typecheck ~env:send_env
      (Receive (Var "c")) =
        Error (Invalid_op ("receive", send_int)));

  test "receive on non-endpoint" (fun () ->
    typecheck (Receive (Bool true)) =
      Error (Expected_endpoint TBool));

  test "receive and destructure" (fun () ->
    let e =
      LetPair ("x", "c1", Receive (Var "c"),
        Close (Var "c1"))
    in
    typecheck ~env:recv_env e = Ok TUnit);

  test "close completed endpoint" (fun () ->
    typecheck ~env:end_env
      (Close (Var "c")) = Ok TUnit);

  test "premature close" (fun () ->
    typecheck ~env:send_env
      (Close (Var "c")) =
        Error (Invalid_op ("close", send_int)));

  test "close non-endpoint" (fun () ->
    typecheck (Close Unit) =
      Error (Expected_endpoint TUnit));

  test "cancel sending endpoint" (fun () ->
    typecheck ~env:send_env
      (Cancel (Var "c")) = Ok TUnit);

  test "cancel receiving endpoint" (fun () ->
    typecheck ~env:recv_env
      (Cancel (Var "c")) = Ok TUnit);

  test "cancel completed endpoint" (fun () ->
    typecheck ~env:end_env
      (Cancel (Var "c")) = Ok TUnit);

  test "cancel non-endpoint" (fun () ->
    typecheck (Cancel (Int 42)) =
      Error (Expected_endpoint TInt));

  test "complete protocol" (fun () ->
    let e =
      Let ("c1", Send (Var "c", Int 42),
        Close (Var "c1"))
    in
    typecheck ~env:send_env e = Ok TUnit);

  test "normal example program" (fun () ->
    check_program Examples.normal = Ok ());

  test "explicit cancellation example" (fun () ->
    check_program Examples.explicit_cancel = Ok ());

  test "incompatible entry protocol" (fun () ->
    let p = {
      Examples.normal with
      protocol = Session_type.End
    } in
    match check_program p with
    | Error (Type_mismatch _) -> true
    | _ -> false);

  QCheck.Test.make ~name:"integer send advances protocol" ~count:200 QCheck.int
    (fun n ->
      typecheck ~env:send_env
        (Send (Var "c", Int n)) =
          Ok (TEndpoint Session_type.End));
]

let ownership_tests = [
  test "ordinary variable can be duplicated" (fun () ->
    let e =
      Let ("x", Int 42,
        Pair (Var "x", Var "x"))
    in
    typecheck e = Ok (TPair (TInt, TInt)));

  test "endpoint cannot be duplicated" (fun () ->
    typecheck ~env:end_env
      (Pair (Var "c", Var "c")) =
        Error (Already_consumed "c"));

  test "endpoint cannot be sent on twice" (fun () ->
    let e =
      Let ("c1", Send (Var "c", Int 10),
        Let ("c2", Send (Var "c", Int 20),
          Unit))
    in
    typecheck ~env:send_env e =
      Error (Already_consumed "c"));

  test "endpoint cannot be closed twice" (fun () ->
    let e =
      Let ("u", Close (Var "c"),
        Close (Var "c"))
    in
    typecheck ~env:end_env e =
      Error (Already_consumed "c"));

  test "endpoint cannot be used after cancellation" (fun () ->
    let e =
      Let ("u", Cancel (Var "c"),
        Close (Var "c"))
    in
    typecheck ~env:end_env e =
      Error (Already_consumed "c"));

  test "unused endpoint parameter" (fun () ->
    typecheck ~env:end_env Unit =
      Error (Unused_resource "c"));

  test "abandoned continuation" (fun () ->
    let e =
      Let ("c1", Send (Var "c", Int 42),
        Unit)
    in
    typecheck ~env:send_env e =
      Error (Unused_resource "c1"));

  test "unused receive continuation" (fun () ->
    let e =
      LetPair ("x", "c1", Receive (Var "c"),
        Var "x")
    in
    typecheck ~env:recv_env e =
      Error (Unused_resource "c1"));

  test "explicit ownership transfer" (fun () ->
    let e =
      Let ("c1", Var "c",
        Close (Var "c1"))
    in
    typecheck ~env:end_env e = Ok TUnit);

  test "use after ownership transfer" (fun () ->
    let e =
      Let ("c1", Var "c",
        Close (Var "c"))
    in
    typecheck ~env:end_env e =
      Error (Already_consumed "c"));

  test "return continuation endpoint" (fun () ->
    let e =
      Let ("c1", Send (Var "c", Int 42),
        Var "c1")
    in
    typecheck ~env:send_env e =
      Ok (TEndpoint Session_type.End));

  test "endpoint inside pair is linear" (fun () ->
    let e =
      Let ("p", Pair (Int 42, Var "c"),
        Pair (Var "p", Var "p"))
    in
    typecheck ~env:end_env e =
      Error (Already_consumed "p"));

  test "nested pair containing endpoint is linear" (fun () ->
    let e =
      Let ("p", Pair (Int 42, Pair (Bool true, Var "c")),
        Pair (Var "p", Var "p"))
    in
    typecheck ~env:end_env e =
      Error (Already_consumed "p"));

  test "destructuring transfers endpoint ownership" (fun () ->
    let e =
      Let ("p", Pair (Int 42, Var "c"),
        LetPair ("x", "c1", Var "p",
          Close (Var "c1")))
    in
    typecheck ~env:end_env e = Ok TUnit);

  test "shadow endpoint with continuation" (fun () ->
    let e =
      Let ("c", Send (Var "c", Int 42),
        Close (Var "c"))
    in
    typecheck ~env:send_env e = Ok TUnit);

  test "consumed binding does not expose shadowed endpoint"
    (fun () ->
      let env = [
        "c", TEndpoint Session_type.End;
        "d", TEndpoint Session_type.End
      ] in
      let e =
        Let ("c", Var "d",
          Let ("u", Cancel (Var "c"),
            Cancel (Var "c")))
      in
      typecheck ~env e =
        Error (Already_consumed "c"));

  test "outer endpoint restored after shadowing" (fun () ->
    let env = [
      "c", TEndpoint Session_type.End;
      "d", TEndpoint Session_type.End
    ] in
    let e =
      Let ("u",
        Let ("c", Var "d", Close (Var "c")),
        Close (Var "c"))
    in
    typecheck ~env e = Ok TUnit);

  test "normal program is linear" (fun () ->
    check_program Examples.normal = Ok ());

  test "explicit cancellation is linear" (fun () ->
    check_program Examples.explicit_cancel = Ok ());

  test "abandonment rejected in linear mode" (fun () ->
    check_program Examples.abandon =
      Error (Unused_resource "c2"));

  QCheck.Test.make ~name:"ordinary integer variable remains unrestricted"
    ~count:200
    QCheck.int
    (fun n ->
      let e =
        Let ("x", Int n,
          Pair (Var "x", Var "x"))
      in
      typecheck e = Ok (TPair (TInt, TInt)));

  QCheck.Test.make ~name:"send followed by reuse is rejected" ~count:200
    (QCheck.pair QCheck.int QCheck.int)
    (fun (n, m) ->
      let e =
        Let ("c1", Send (Var "c", Int n),
          Send (Var "c", Int m))
      in
      typecheck ~env:send_env e =
        Error (Already_consumed "c"));
]

let () = QCheck_runner.run_tests_main
  (ordinary_tests @ session_tests @ ownership_tests)
