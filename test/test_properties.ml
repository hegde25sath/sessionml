open Sessionml
open Syntax

module R = Runtime
module E = Eval
module S = Session_type
module T = Typing

type action = R.side * R.payload

let payload_ty = function
  | R.VInt _ -> S.Int
  | R.VBool _ -> S.Bool
  | R.VString _ -> S.String
  | R.VUnit -> S.Unit

let literal = function
  | R.VInt n -> Int n
  | R.VBool b -> Bool b
  | R.VString s -> String s
  | R.VUnit -> Unit

let protocol_of actions =
  List.fold_right
    (fun (sender, payload) next ->
      let t = payload_ty payload in
      match sender with
      | R.A -> S.Send (t, next)
      | R.B -> S.Recv (t, next))
    actions
    S.End

let rec body side remaining actions =
  match remaining, actions with
  | Some 0, _ ->
      Unit

  | _, [] ->
      Close (Var "c")

  | _, (sender, payload) :: rest ->
      let remaining' =
        Option.map (fun n -> n - 1) remaining
      in

      let next =
        body side remaining' rest
      in

      if sender = side then
        Let (
          "c",
          Send (Var "c", literal payload),
          next
        )
      else
        LetPair (
          "x", "c",
          Receive (Var "c"),
          next
        )

let make_program actions abandonment =
  let protocol = protocol_of actions in

  let remaining side =
    match abandonment with
    | Some (owner, n) when owner = side ->
        Some n
    | _ ->
        None
  in

  let a : func = {
    name = "a";
    param = "c";
    param_ty = TEndpoint protocol;
    return_ty = TUnit;
    body =
      body R.A (remaining R.A) actions;
  } in

  let b : func = {
    name = "b";
    param = "c";
    param_ty =
      TEndpoint (S.dual protocol);
    return_ty = TUnit;
    body =
      body R.B (remaining R.B) actions;
  } in

  {
    functions = [a; b];
    protocol;
    sender = "a";
    receiver = "b";
  }

let rec strip_queue protocol queue =
  match protocol, queue with
  | _, [] ->
      Some protocol

  | S.Recv (t, next), payload :: rest
      when t = payload_ty payload ->
      strip_queue next rest

  | _ ->
      None

let lifecycle_ok session side =
  let status = R.status session side in
  let protocol = R.protocol session side in
  let queue = R.inbox session side in

  match status with
  | R.Open ->
      true

  | R.Closing
  | R.Closed ->
      protocol = S.End
      && queue = []

  | R.Abandoned ->
      queue = []

let invariant session =
  let qa = R.inbox session R.A in
  let qb = R.inbox session R.B in

  let sa = R.protocol session R.A in
  let sb = R.protocol session R.B in

  let a_abandoned =
    R.status session R.A = R.Abandoned
  in

  let b_abandoned =
    R.status session R.B = R.Abandoned
  in

  lifecycle_ok session R.A
  && lifecycle_ok session R.B

  && (
    match a_abandoned, b_abandoned with
    | true, true ->
        qa = [] && qb = []

    | true, false ->
        strip_queue sb qb <> None

    | false, true ->
        strip_queue sa qa <> None

    | false, false ->
        (qa = [] || qb = [])

        && (
          match
            strip_queue sa qa,
            strip_queue sb qb
          with
          | Some sa', Some sb' ->
              sa' = S.dual sb'
          | _ ->
              false
        )
  )

let gen_payload =
  let open QCheck.Gen in

  oneof [
    map (fun n -> R.VInt n) int;
    map (fun b -> R.VBool b) bool;
    map (fun s -> R.VString s) string;
    return R.VUnit;
  ]

let gen_action =
  let open QCheck.Gen in

  map
    (fun (b, payload) ->
      (if b then R.A else R.B), payload)
    (pair bool gen_payload)

let arb_actions =
  QCheck.make
    ~print:(fun actions ->
      String.concat "; "
        (List.map
          (fun (side, payload) ->
            Pretty.side side ^ ": "
            ^ Pretty.payload payload)
          actions))
    QCheck.Gen.(
      list_size (int_range 0 12) gen_action
    )

let run mode program =
  match T.elaborate mode program with
  | Error err ->
      failwith (Pretty.type_error err)

  | Ok core ->
      let invariant_ok = ref true in

      let on_step session =
        invariant_ok :=
          !invariant_ok && invariant session
      in

      let report =
        E.run ~on_step core
      in

      report, !invariant_ok

let received side (report : E.report) =
  List.filter_map
    (function
      | (s, E.Received payload) when s = side ->
          Some payload
      | _ ->
          None)
    report.events

let sent side (report : E.report) =
  List.filter_map
    (function
      | (s, E.Sent (payload, _)) when s = side ->
          Some payload
      | _ ->
          None)
    report.events

let messages_from side actions =
  List.filter_map
    (fun (sender, payload) ->
      if sender = side then Some payload
      else None)
    actions

let rec take n xs =
  if n <= 0 then []
  else
    match xs with
    | [] -> []
    | x :: rest -> x :: take (n - 1) rest

let rec drop n xs =
  if n <= 0 then xs
  else
    match xs with
    | [] -> []
    | _ :: rest -> drop (n - 1) rest

let result side (r : E.report) =
  match side with
  | R.A -> r.a
  | R.B -> r.b

let rec before_missing_send abandoned = function
  | [] -> []

  | (sender, _) :: _
      when sender = abandoned ->
      []

  | action :: rest ->
      action :: before_missing_send abandoned rest

let properties = [
  QCheck.Test.make
    ~name:"generated complete protocols execute safely"
    ~count:200
    arb_actions
    (fun actions ->
      let program = make_program actions None in

      let r, consistent =
        run T.Linear program
      in

      consistent
      && r.termination = E.Completed
      && r.a = E.Returned E.VUnit
      && r.b = E.Returned E.VUnit

      && sent R.A r = messages_from R.A actions
      && sent R.B r = messages_from R.B actions

      && received R.A r = messages_from R.B actions
      && received R.B r = messages_from R.A actions

      && R.status r.session R.A = R.Closed
      && R.status r.session R.B = R.Closed

      && R.inbox r.session R.A = []
      && R.inbox r.session R.B = []);

  QCheck.Test.make
    ~name:"generated abandonment is safe at every position"
    ~count:200
    arb_actions
    (fun actions ->
      let check_cut abandoned n =
        let survivor = R.peer abandoned in

        let prefix = take n actions in
        let suffix = drop n actions in

        let survivor_actions =
          prefix
          @ before_missing_send abandoned suffix
        in

        let expected_observation =
          if List.exists
               (fun (s, _) -> s = abandoned)
               suffix
          then E.ReceiveOp
          else E.CloseOp
        in

        let program =
          make_program actions
            (Some (abandoned, n))
        in

        match T.elaborate T.Linear program with
        | Ok _ ->
            false

        | Error (T.Unused_resource _) ->
            let r, consistent =
              run T.Affine program
            in

            consistent
            && r.termination = E.Completed

            && result abandoned r =
                 E.Returned E.VUnit

            && result survivor r =
                 E.Cancelled

            && sent abandoned r =
                 messages_from abandoned prefix

            && received abandoned r =
                 messages_from survivor prefix

            && received survivor r =
                 messages_from abandoned prefix

            && sent survivor r =
                 messages_from survivor survivor_actions

            && List.mem
                 (survivor,
                  E.ObservedCancellation
                    expected_observation)
                 r.events

            && R.status r.session R.A =
                 R.Abandoned

            && R.status r.session R.B =
                 R.Abandoned

            && R.inbox r.session R.A = []
            && R.inbox r.session R.B = []

        | Error _ ->
            false
      in

      let positions =
        List.init (List.length actions + 1)
          Fun.id
      in

      List.for_all
        (fun side ->
          List.for_all (check_cut side) positions)
        [R.A; R.B]);

  QCheck.Test.make ~name:"generated linear programs agree in affine mode"
    ~count:200
    arb_actions
    (fun actions ->
      let program =
        make_program actions None
      in

      match
        T.elaborate T.Linear program,
        T.elaborate T.Affine program
      with
      | Ok linear, Ok affine ->
          Core.to_syntax linear =
            Core.to_syntax affine
      | _ ->
          false);
]

let () = QCheck_runner.run_tests_main properties
