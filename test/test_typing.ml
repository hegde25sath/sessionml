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

let finish : func = {
  name = "finish";
  param = "c";
  param_ty = TEndpoint Session_type.End;
  return_ty = TUnit;
  body = Close (Var "c");
}

let transfer : func = {
  name = "transfer";
  param = "c";
  param_ty = TEndpoint Session_type.End;
  return_ty = TEndpoint Session_type.End;
  body = Var "c";
}

let control_flow_tests = [
  test "both branches consume endpoint" (fun () ->
    let e =
      If (Bool true,
        Close (Var "c"),
        Cancel (Var "c"))
    in
    typecheck ~env:end_env e = Ok TUnit);

  test "inconsistent branch ownership" (fun () ->
    let e =
      If (Bool true,
        Cancel (Var "c"),
        Unit)
    in
    typecheck ~env:end_env e =
      Error Branch_ownership_mismatch);

  test "endpoint retained across conditional" (fun () ->
    let e =
      Let ("x", If (Bool true, Int 1, Int 2),
        Close (Var "c"))
    in
    typecheck ~env:end_env e = Ok TUnit);

  test "condition consumes endpoint" (fun () ->
    let cond =
      Let ("u", Cancel (Var "c"),
        Bool true)
    in
    let e = If (cond, Unit, Unit) in
    typecheck ~env:end_env e = Ok TUnit);

  test "condition ownership passed to branches" (fun () ->
    let cond =
      Let ("u", Cancel (Var "c"),
        Bool true)
    in
    let e =
      If (cond,
        Close (Var "c"),
        Unit)
    in
    typecheck ~env:end_env e =
      Error (Already_consumed "c"));

  test "conditional returns continuation endpoint"
    (fun () ->
      let e =
        If (Bool true,
          Send (Var "c", Int 10),
          Send (Var "c", Int 20))
      in
      typecheck ~env:send_env e =
        Ok (TEndpoint Session_type.End));

  test "conditional branch checked even if not taken"
    (fun () ->
      let e =
        If (Bool true,
          Close (Var "c"),
          Send (Var "c", Int 10))
      in
      typecheck ~env:end_env e =
        Error (
          Invalid_op ("send", Session_type.End)
        ));

  test "function consumes endpoint parameter" (fun () ->
    check_func [finish] finish = Ok ());

  test "function cannot abandon endpoint parameter"
    (fun () ->
      let f = { finish with body = Unit } in
      check_func [f] f =
        Error (Unused_resource "c"));

  test "function call transfers ownership" (fun () ->
    typecheck ~functions:[finish] ~env:end_env
      (Call ("finish", Var "c")) = Ok TUnit);

  test "caller cannot reuse transferred endpoint"
    (fun () ->
      let e =
        Let ("u", Call ("finish", Var "c"),
          Close (Var "c"))
      in
      typecheck ~functions:[finish] ~env:end_env e =
        Error (Already_consumed "c"));

  test "function returns endpoint" (fun () ->
    check_func [transfer] transfer = Ok ());

  test "caller receives returned endpoint" (fun () ->
    let e =
      Let ("c1", Call ("transfer", Var "c"),
        Close (Var "c1"))
    in
    typecheck ~functions:[transfer] ~env:end_env e =
      Ok TUnit);

  test "duplicate function rejected" (fun () ->
    let p = {
      Examples.normal with
      functions =
        identity :: identity :: Examples.normal.functions
    } in
    check_program p =
      Error (Dup_func "identity"));

  test "direct recursion rejected" (fun () ->
    let f = {
      identity with
      name = "loop";
      body = Call ("loop", Var "x")
    } in
    let p = {
      Examples.normal with
      functions = f :: Examples.normal.functions
    } in
    check_program p =
      Error (Recursive_func "loop"));

  test "mutual recursion rejected" (fun () ->
    let f = {
      identity with
      name = "f";
      body = Call ("g", Var "x")
    } in
    let g = {
      identity with
      name = "g";
      body = Call ("f", Var "x")
    } in
    let p = {
      Examples.normal with
      functions = f :: g :: Examples.normal.functions
    } in
    match check_program p with
    | Error (Recursive_func _) -> true
    | _ -> false);

  test "acyclic function calls accepted" (fun () ->
    let f = {
      identity with
      name = "f";
      body = Call ("identity", Var "x")
    } in
    let g = {
      identity with
      name = "g";
      body = Call ("identity", Var "x")
    } in
    let h = {
      identity with
      name = "h";
      return_ty = TPair (TInt, TInt);
      body = Pair (
        Call ("f", Var "x"),
        Call ("g", Var "x")
      )
    } in
    let p = {
      Examples.normal with
      functions =
        [identity; f; g; h] @ Examples.normal.functions
    } in
    check_program p = Ok ());

  test "unknown function in program rejected" (fun () ->
    let f = {
      identity with
      name = "bad";
      body = Call ("missing", Var "x")
    } in
    let p = {
      Examples.normal with
      functions = f :: Examples.normal.functions
    } in
    check_program p =
      Error (Unknown_func "missing"));

  QCheck.Test.make ~name:"consistent branch ownership independent of condition"
    ~count:200
    QCheck.bool
    (fun b ->
      let e =
        If (Bool b,
          Close (Var "c"),
          Cancel (Var "c"))
      in
      typecheck ~env:end_env e = Ok TUnit);
]

let elaboration_tests = [
  test "linear elaboration preserves normal program"
    (fun () ->
      match elaborate Linear Examples.normal with
      | Ok core ->
          Core.to_syntax core = Examples.normal
      | Error _ -> false);

  test "linear elaboration preserves explicit cancellation"
    (fun () ->
      match elaborate Linear Examples.explicit_cancel with
      | Ok core ->
          Core.to_syntax core = Examples.explicit_cancel
      | Error _ -> false);

  test "linear elaboration rejects abandonment"
    (fun () ->
      elaborate Linear Examples.abandon =
        Error (Unused_resource "c2"));

  test "linear elaboration rejects invalid entry protocol"
    (fun () ->
      let p = {
        Examples.normal with
        protocol = Session_type.End
      } in
      match elaborate Linear p with
      | Error (Type_mismatch _) -> true
      | _ -> false);
]

let rec count_cancels = function
  | Int _
  | Bool _
  | String _
  | Unit
  | Var _ -> 0
  | Cancel e -> 1 + count_cancels e
  | Pair (e1, e2)
  | Let (_, e1, e2)
  | LetPair (_, _, e1, e2)
  | Send (e1, e2) ->
      count_cancels e1 + count_cancels e2
  | If (cond, e1, e2) ->
      count_cancels cond
      + count_cancels e1
      + count_cancels e2
  | Call (_, e)
  | Receive e
  | Close e ->
      count_cancels e

let program_cancels (p : program) =
  List.fold_left
    (fun n (f : func) ->
      n + count_cancels f.body)
    0
    p.functions

let elaborate_helper (f : func) =
  let p = {
    Examples.normal with
    functions = f :: Examples.normal.functions
  } in

  let* core = elaborate Affine p in
  let p' = Core.to_syntax core in

  lookup_function p'.functions f.name

let affine_tests = [
  test "affine accepts abandoned endpoint" (fun () ->
    match elaborate Affine Examples.abandon with
    | Ok _ -> true
    | Error _ -> false);

  test "affine elaboration produces linear core"
    (fun () ->
      match elaborate Affine Examples.abandon with
      | Ok core ->
          check_program (Core.to_syntax core) = Ok ()
      | Error _ -> false);

  test "affine inserts exactly one cancellation"
    (fun () ->
      match elaborate Affine Examples.abandon with
      | Ok core ->
          program_cancels (Core.to_syntax core) = 1
      | Error _ -> false);

  test "normal program is unchanged in affine mode"
    (fun () ->
      match elaborate Affine Examples.normal with
      | Ok core ->
          Core.to_syntax core = Examples.normal
      | Error _ -> false);

  test "explicit cancellation does not duplicate cleanup"
    (fun () ->
      match elaborate Affine Examples.explicit_cancel with
      | Ok core ->
          Core.to_syntax core = Examples.explicit_cancel
      | Error _ -> false);

  test "cancellation targets the abandoned continuation"
    (fun () ->
      match elaborate Affine Examples.abandon with
      | Error _ -> false

      | Ok core ->
          let p = Core.to_syntax core in

          (match lookup_function p.functions p.sender with
           | Ok f ->
               (match f.body with
                | Let ("c1", _,
                    Let ("c2", _,
                      Let (r, Unit,
                        Let (_, Cancel (Var "c2"),
                          Var r')))) ->
                    r = r'

                | _ -> false)

           | Error _ -> false));

  test "affine still rejects endpoint duplication"
    (fun () ->
      let f = {
        finish with
        name = "duplicate";
        return_ty =
          TPair (
            TEndpoint Session_type.End,
            TEndpoint Session_type.End
          );
        body = Pair (Var "c", Var "c")
      } in

      elaborate_helper f =
        Error (Already_consumed "c"));

  test "affine still rejects protocol violations"
    (fun () ->
      let f = {
        finish with
        name = "invalid";
        body = Close (Int 42)
      } in

      elaborate_helper f =
        Error (Expected_endpoint TInt));
]

let cleanup_tests = [
  test "unused function parameter is cancelled"
    (fun () ->
      let f = {
        finish with
        name = "abandon_parameter";
        body = Unit
      } in

      match elaborate_helper f with
      | Ok f' ->
          count_cancels f'.body = 1
      | Error _ -> false);

  test "cleanup preserves original return value"
    (fun () ->
      let f = {
        finish with
        name = "return_integer";
        return_ty = TInt;
        body = Int 42
      } in

      match elaborate_helper f with
      | Ok f' ->
          (match f'.body with
           | Let (r, Int 42,
               Let (_, Cancel (Var "c"), Var r')) ->
               r = r'
           | _ -> false)

      | Error _ -> false);

  test "returned endpoint is not cancelled"
    (fun () ->
      match elaborate_helper transfer with
      | Ok f' ->
          f'.body = transfer.body
      | Error _ -> false);

  test "transferred endpoint is not cancelled again"
    (fun () ->
      let f = {
        finish with
        name = "move_endpoint";
        body =
          Let ("c1", Var "c",
            Close (Var "c1"))
      } in

      match elaborate_helper f with
      | Ok f' ->
          count_cancels f'.body = 0
      | Error _ -> false);

  test "abandoned endpoint inside pair is cancelled"
    (fun () ->
      let f = {
        finish with
        name = "abandon_pair";
        body =
          Let ("p", Pair (Int 42, Var "c"),
            Unit)
      } in

      match elaborate_helper f with
      | Ok f' ->
          count_cancels f'.body = 1
      | Error _ -> false);

  test "nested resource pair is cancelled"
    (fun () ->
      let f = {
        finish with
        name = "abandon_nested_pair";
        body =
          Let ("p",
            Pair (Int 42,
              Pair (Bool true, Var "c")),
            Unit)
      } in

      match elaborate_helper f with
      | Ok f' ->
          count_cancels f'.body = 1
      | Error _ -> false);

  test "unused receive continuation is cancelled"
    (fun () ->
      let f = {
        name = "receive_and_abandon";
        param = "c";
        param_ty = TEndpoint recv_int;
        return_ty = TInt;
        body =
          LetPair ("x", "c1", Receive (Var "c"),
            Var "x")
      } in

      match elaborate_helper f with
      | Ok f' ->
          count_cancels f'.body = 1
      | Error _ -> false);

  test "cleanup of multiple resources in pair"
    (fun () ->
      let endpoint =
        TEndpoint Session_type.End
      in

      let f = {
        name = "abandon_multiple";
        param = "p";
        param_ty = TPair (endpoint, endpoint);
        return_ty = TUnit;
        body = Unit
      } in

      match elaborate_helper f with
      | Ok f' ->
          count_cancels f'.body = 2
      | Error _ -> false);
]

let hygiene_tests = [
  test "shadowing does not prevent outer cleanup"
    (fun () ->
      let f = {
        finish with
        name = "shadow_endpoint";
        return_ty = TInt;
        body =
          Let ("c", Int 42, Var "c")
      } in

      match elaborate_helper f with
      | Ok f' ->
          count_cancels f'.body = 1
      | Error _ -> false);

  test "compiler-generated names avoid capture"
    (fun () ->
      let f = {
        finish with
        name = "freshness";
        param = "__sessionml0";
        return_ty = TInt;
        body = Int 42
      } in

      match elaborate_helper f with
      | Ok f' ->
          (match f'.body with
           | Let (r, Int 42,
               Let (_, Cancel (Var x), Var r')) ->
               x = "__sessionml0"
               && r <> x
               && r = r'
           | _ -> false)

      | Error _ -> false);

  test "branch-local abandonment is elaborated"
    (fun () ->
      let f = {
        finish with
        name = "branch_cleanup";
        body =
          If (Bool true,
            Let ("d", Var "c", Unit),
            Cancel (Var "c"))
      } in

      match elaborate_helper f with
      | Ok f' ->
          count_cancels f'.body = 2
      | Error _ -> false);

  test "inconsistent branch ownership remains rejected"
    (fun () ->
      let f = {
        finish with
        name = "inconsistent";
        body =
          If (Bool true,
            Cancel (Var "c"),
            Unit)
      } in

      elaborate_helper f =
        Error Branch_ownership_mismatch);
]

let affine_properties = [
  QCheck.Test.make
    ~name:"affine elaboration preserves linear programs"
    ~count:200
    QCheck.int
    (fun n ->
      let f = {
        finish with
        name = "linear_helper";
        return_ty = TInt;
        body =
          Let ("u", Close (Var "c"), Int n)
      } in

      let p = {
        Examples.normal with
        functions = f :: Examples.normal.functions
      } in

      match elaborate Linear p, elaborate Affine p with
      | Ok linear, Ok affine ->
          Core.to_syntax linear =
            Core.to_syntax affine

      | _ -> false);

  QCheck.Test.make
    ~name:"affine cleanup preserves generated return value"
    ~count:200
    QCheck.int
    (fun n ->
      let f = {
        finish with
        name = "affine_helper";
        return_ty = TInt;
        body = Int n
      } in

      match elaborate_helper f with
      | Ok f' ->
          (match f'.body with
           | Let (r, Int m,
               Let (_, Cancel (Var "c"), Var r')) ->
               n = m && r = r'
           | _ -> false)
      | Error _ -> false);
]

let () =
  QCheck_runner.run_tests_main
    (ordinary_tests
     @ session_tests
     @ ownership_tests
     @ control_flow_tests
     @ elaboration_tests
     @ affine_tests
     @ cleanup_tests
     @ hygiene_tests
     @ affine_properties)
