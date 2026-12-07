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

  QCheck.Test.make
    ~name:"let preserves integer type"
    ~count:200
    QCheck.int
    (fun n ->
      typecheck (Let ("x", Int n, Var "x")) =
        Ok TInt);
]

let () = QCheck_runner.run_tests_main ordinary_tests
