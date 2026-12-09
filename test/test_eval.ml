(* end to end tests *)
(* source -> elaboration -> evaluation -> runtime outcome *)

open Sessionml
open Syntax

let test name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit
    (fun () -> f ())

let run ?(max_rounds = 100_000) mode program =
  match Typing.elaborate mode program with
  | Ok core ->
      Eval.run ~max_rounds core
  | Error _ ->
      failwith "test program failed elaboration"

let events_for side (r : Eval.report) =
  List.filter_map
    (fun (s, event) ->
      if s = side then Some event
      else None)
    r.events

let received side r =
  List.filter_map
    (function
      | Eval.Received payload -> Some payload
      | _ -> None)
    (events_for side r)

let sent side r =
  List.filter_map
    (function
      | Eval.Sent (payload, delivery) ->
          Some (payload, delivery)
      | _ -> None)
    (events_for side r)

let normal_payloads = [
  Runtime.VInt 10;
  Runtime.VInt 20;
  Runtime.VBool true;
]

let end_program body =
  let endpoint =
    TEndpoint Session_type.End
  in

  let a : func = {
    name = "a";
    param = "c";
    param_ty = endpoint;
    return_ty = TUnit;
    body;
  } in

  let b : func = {
    a with
    name = "b";
    body = Close (Var "c");
  } in

  {
    functions = [a; b];
    protocol = Session_type.End;
    sender = "a";
    receiver = "b";
  }

let evaluation_tests = [
  test "normal program completes"
    (fun () ->
      let r = run Typing.Linear Examples.normal in

      r.termination = Eval.Completed
      && r.a = Eval.Returned Eval.VUnit
      && r.b = Eval.Returned Eval.VUnit
      && Runtime.status r.session Runtime.A =
           Runtime.Closed
      && Runtime.status r.session Runtime.B =
           Runtime.Closed);

  test "normal program delivers all messages in order"
    (fun () ->
      let r = run Typing.Linear Examples.normal in

      received Runtime.B r = normal_payloads
      && Runtime.inbox r.session Runtime.B = []);

  test "blocking does not duplicate sends"
    (fun () ->
      let r = run Typing.Linear Examples.normal in

      sent Runtime.A r =
        List.map
          (fun payload -> payload, Eval.Enqueued)
          normal_payloads);

  test "affine abandonment completes"
    (fun () ->
      let r = run Typing.Affine Examples.abandon in

      r.termination = Eval.Completed
      && r.a = Eval.Returned Eval.VUnit
      && r.b = Eval.Cancelled);

  test "affine abandonment preserves queued messages"
    (fun () ->
      let r = run Typing.Affine Examples.abandon in

      received Runtime.B r = [
        Runtime.VInt 10;
        Runtime.VInt 20;
      ]

      && events_for Runtime.B r = [
        Eval.Received (Runtime.VInt 10);
        Eval.Received (Runtime.VInt 20);
        Eval.ObservedCancellation Eval.ReceiveOp;
      ]);

  test "implicit and explicit cancellation agree"
    (fun () ->
      let implicit =
        run Typing.Affine Examples.abandon
      in

      let explicit =
        run Typing.Linear Examples.explicit_cancel
      in

      implicit.termination = Eval.Completed
      && explicit.termination = Eval.Completed
      && implicit.a = explicit.a
      && implicit.b = explicit.b

      && events_for Runtime.A implicit =
           events_for Runtime.A explicit

      && events_for Runtime.B implicit =
           events_for Runtime.B explicit);

  test "peer cancellation does not make sends fail"
    (fun () ->
      let r = run Typing.Linear Examples.discard in

      r.termination = Eval.Completed
      && r.a = Eval.Cancelled
      && r.b = Eval.Returned Eval.VUnit

      && sent Runtime.A r =
        List.map
          (fun payload -> payload, Eval.Discarded)
          normal_payloads

      && Runtime.inbox r.session Runtime.B = []

      && List.mem
        (Runtime.A,
         Eval.ObservedCancellation Eval.CloseOp)
        r.events);

  test "ordinary expressions and conditional evaluation"
    (fun () ->
      let body =
        LetPair ("x", "b",
          Pair (Int 42, Bool true),

          Let ("u",
            If (Var "b",
              Close (Var "c"),
              Cancel (Var "c")),

            Unit))
      in

      let r = run Typing.Linear (end_program body) in

      r.termination = Eval.Completed
      && r.a = Eval.Returned Eval.VUnit
      && r.b = Eval.Returned Eval.VUnit

      && not (
        List.mem
          (Runtime.A, Eval.CancelledEndpoint)
          r.events
      ));

  test "function call transfers endpoint and returns"
    (fun () ->
      let endpoint =
        TEndpoint Session_type.End
      in

      let transfer : func = {
        name = "transfer";
        param = "d";
        param_ty = endpoint;
        return_ty = endpoint;
        body = Var "d";
      } in

      let body =
        Let ("c1", Call ("transfer", Var "c"),
          Close (Var "c1"))
      in

      let p = end_program body in

      let p = {
        p with
        functions = transfer :: p.functions;
      } in

      let r = run Typing.Linear p in

      r.termination = Eval.Completed
      && r.a = Eval.Returned Eval.VUnit
      && r.b = Eval.Returned Eval.VUnit);

  test "abandoned composite resource is cancelled"
    (fun () ->
      let body =
        Let ("p",
          Pair (Int 42,
            Pair (Bool true, Var "c")),
          Unit)
      in

      let r = run Typing.Affine (end_program body) in

      r.termination = Eval.Completed
      && r.a = Eval.Returned Eval.VUnit
      && r.b = Eval.Cancelled

      && events_for Runtime.A r = [
        Eval.CancelledEndpoint
      ]);

  test "round limit is distinct from deadlock"
    (fun () ->
      let r =
        run ~max_rounds:0
          Typing.Linear Examples.normal
      in

      r.termination = Eval.RoundLimit
      && r.rounds = 0
      && r.a = Eval.Running
      && r.b = Eval.Running
      && r.events = []);

  test "receiver drains messages after sender cancellation"
    (fun () ->
      let r = run Typing.Affine Examples.drain in

      r.termination = Eval.Completed

      && r.events = [
        Runtime.A,
          Eval.Sent (Runtime.VInt 10, Eval.Enqueued);

        Runtime.A,
          Eval.Sent (Runtime.VInt 20, Eval.Enqueued);

        Runtime.A,
          Eval.CancelledEndpoint;

        Runtime.B,
          Eval.Received (Runtime.VInt 10);

        Runtime.B,
          Eval.Received (Runtime.VInt 20);

        Runtime.B,
          Eval.ObservedCancellation Eval.ReceiveOp;
      ]);
]

let () = QCheck_runner.run_tests_main evaluation_tests
