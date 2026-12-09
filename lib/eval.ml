open Syntax

type value =
  | VInt of int
  | VBool of bool
  | VString of string
  | VUnit
  | VPair of value * value
  | VEndpoint of Runtime.side

type env = (name * value) list

type frame =
  | PairLeft of expr * env
  | PairRight of value
  | Bind of name * expr * env
  | BindPair of name * name * expr * env
  | Branch of expr * expr * env
  | Apply of name
  | SendEndpoint of expr * env
  | SendPayload of Runtime.side
  | ReceiveEndpoint
  | CloseEndpoint
  | CancelEndpoint

type control =
  | Eval of expr * env
  | Return of value
  | WaitReceive of Runtime.side
  | WaitClose of Runtime.side
  | Done of value
  | Aborted

type process = {
  side : Runtime.side;
  mutable control : control;
  mutable stack : frame list;
}

type delivery =
  | Enqueued
  | Discarded

type operation =
  | ReceiveOp
  | CloseOp

type event =
  | Sent of Runtime.payload * delivery
  | Received of Runtime.payload
  | CloseStarted
  | Closed
  | CancelledEndpoint
  | ObservedCancellation of operation

type process_result =
  | Running
  | Returned of value
  | Cancelled

type termination =
  | Completed
  | Stuck
  | RoundLimit

type report = {
  termination : termination;
  a : process_result;
  b : process_result;
  events : (Runtime.side * event) list;
  rounds : int;
  session : Runtime.t;
}
let lookup env x =
  match List.assoc_opt x env with
  | Some v -> v
  | None ->
      failwith ("unbound runtime variable: " ^ x)

let lookup_function (functions : func list) name =
  match List.find_opt
    (fun (f : func) -> f.name = name)
    functions
  with
  | Some f -> f
  | None ->
      failwith ("unknown runtime function: " ^ name)

let expect_endpoint = function
  | VEndpoint side -> side
  | _ -> failwith "expected endpoint"

let expect_bool = function
  | VBool b -> b
  | _ -> failwith "expected boolean"

let to_payload = function
  | VInt n -> Runtime.VInt n
  | VBool b -> Runtime.VBool b
  | VString s -> Runtime.VString s
  | VUnit -> Runtime.VUnit
  | _ -> failwith "invalid message payload"

let of_payload = function
  | Runtime.VInt n -> VInt n
  | Runtime.VBool b -> VBool b
  | Runtime.VString s -> VString s
  | Runtime.VUnit -> VUnit

let make_process functions name side =
  let f = lookup_function functions name in

  {
    side;
    control =
      Eval (f.body, [f.param, VEndpoint side]);
    stack = [];
  }

let process_result p =
  match p.control with
  | Done v -> Returned v
  | Aborted -> Cancelled
  | _ -> Running

let is_terminal p =
  match p.control with
  | Done _
  | Aborted -> true
  | _ -> false

let step session functions emit p =
  let advance control =
    p.control <- control;
    true
  in

  let push frame control =
    p.stack <- frame :: p.stack;
    advance control
  in

  let abort operation =
    emit p.side (ObservedCancellation operation);
    p.stack <- [];
    advance Aborted
  in

  match p.control with
  | Done _
  | Aborted ->
      false
  | Eval (e, env) ->
      (match e with
       | Int n -> advance (Return (VInt n))
       | Bool b -> advance (Return (VBool b))
       | String s -> advance (Return (VString s))
       | Unit -> advance (Return VUnit)
       | Var x -> advance (Return (lookup env x))
       | Pair (e1, e2) ->
           push
             (PairLeft (e2, env))
             (Eval (e1, env))
       | Let (x, e1, e2) ->
           push
             (Bind (x, e2, env))
             (Eval (e1, env))
       | LetPair (x, y, e1, e2) -> push
             (BindPair (x, y, e2, env))
             (Eval (e1, env))
       | If (cond, e1, e2) -> push (Branch (e1, e2, env)) (Eval (cond, env))
       | Call (f, arg) -> push (Apply f) (Eval (arg, env))
       | Send (c, v) -> push (SendEndpoint (v, env)) (Eval (c, env))
       | Receive c -> push ReceiveEndpoint (Eval (c, env))
       | Close c -> push CloseEndpoint (Eval (c, env))
       | Cancel c -> push CancelEndpoint (Eval (c, env)))
  | Return v ->
      (match p.stack with
       | [] -> advance (Done v)
       | frame :: rest ->
           p.stack <- rest;
           (match frame with
            | PairLeft (e2, env) ->
                push
                  (PairRight v)
                  (Eval (e2, env))
            | PairRight v1 ->  advance (Return (VPair (v1, v)))
            | Bind (x, body, env) -> advance (Eval (body, (x, v) :: env))
            | BindPair (x, y, body, env) ->
                (match v with
                 | VPair (v1, v2) ->
                     let env' =
                       (y, v2) :: (x, v1) :: env
                     in
                     advance (Eval (body, env'))
                 | _ -> failwith "expected runtime pair")
            | Branch (e1, e2, env) ->
                if expect_bool v then
                  advance (Eval (e1, env))
                else
                  advance (Eval (e2, env))
            | Apply name ->
                let f = lookup_function functions name in
                advance (Eval (f.body, [f.param, v]))
            | SendEndpoint (payload, env) ->
                let side = expect_endpoint v in

                push
                  (SendPayload side)
                  (Eval (payload, env))
            | SendPayload side ->
                let payload = to_payload v in

                let delivery =
                  if Runtime.status session
                       (Runtime.peer side)
                     = Runtime.Abandoned
                  then Discarded
                  else Enqueued
                in

                let next =
                  Runtime.send session side payload
                in

                emit p.side (Sent (payload, delivery));

                advance
                  (Return (VEndpoint next))
            | ReceiveEndpoint ->
                advance
                  (WaitReceive (expect_endpoint v))
            | CloseEndpoint ->
                advance
                  (WaitClose (expect_endpoint v))
            | CancelEndpoint ->
                let side = expect_endpoint v in

                Runtime.cancel session side;

                emit p.side CancelledEndpoint;

                advance (Return VUnit)))
  | WaitReceive side ->
      (match Runtime.receive session side with
       | Runtime.Ready (payload, next) ->
           emit p.side (Received payload);

           advance
             (Return (
               VPair (
                 of_payload payload,
                 VEndpoint next
               )
             ))
       | Runtime.Blocked -> false
       | Runtime.Cancelled -> abort ReceiveOp
       | Runtime.Pending -> failwith "receive unexpectedly pending")
  | WaitClose side ->
      (match Runtime.close session side with
       | Runtime.Ready () ->
           emit p.side Closed;
           advance (Return VUnit)
       | Runtime.Pending ->
           emit p.side CloseStarted;
           true
       | Runtime.Blocked -> false
       | Runtime.Cancelled ->
           abort CloseOp)

let run
    ?(max_rounds = 100_000)
    ?(on_step = fun (_ : Runtime.t) -> ())
    core =
  if max_rounds < 0 then
    invalid_arg "negative round limit";

  let program = Core.to_syntax core in

  let session = Runtime.create program.protocol in
  on_step session;

  let a =
    make_process program.functions
      program.sender Runtime.A
  in

  let b =
    make_process program.functions
      program.receiver Runtime.B
  in

  let events = ref [] in

  let emit side event =
    events := (side, event) :: !events
  in

  let finish termination rounds = {
    termination;
    a = process_result a;
    b = process_result b;
    events = List.rev !events;
    rounds;
    session;
  } in

  let rec loop rounds =
    if is_terminal a && is_terminal b then
      finish Completed rounds

    else if rounds >= max_rounds then
      finish RoundLimit rounds

    else
      let progress_a =
        step session program.functions emit a
      in

      if progress_a then on_step session;

      let progress_b =
        step session program.functions emit b
      in

      if progress_b then on_step session;

      if not progress_a && not progress_b then
        finish Stuck (rounds + 1)

      else
        loop (rounds + 1)
  in
  loop 0
