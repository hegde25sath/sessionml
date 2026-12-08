type side =
  | A
  | B

type payload =
  | VInt of int
  | VBool of bool
  | VString of string
  | VUnit

type lifecycle =
  | Open
  | Closing
  | Closed
  | Abandoned

type 'a outcome =
  | Ready of 'a
  | Blocked
  | Pending
  | Cancelled

type endpoint = {
  mutable protocol : Session_type.t;
  mutable status : lifecycle;
  inbox : payload Queue.t;
}

type t = {
  a : endpoint;
  b : endpoint;
}

let make_endpoint protocol = {
  protocol;
  status = Open;
  inbox = Queue.create ();
}

let create protocol = {
  a = make_endpoint protocol;
  b = make_endpoint (Session_type.dual protocol);
}

let peer = function
  | A -> B
  | B -> A

let endpoint session = function
  | A -> session.a
  | B -> session.b

let status session side = (endpoint session side).status

let protocol session side = (endpoint session side).protocol

let inbox session side =
  Queue.to_seq (endpoint session side).inbox
  |> List.of_seq

let payload_type = function
  | VInt _ -> Session_type.Int
  | VBool _ -> Session_type.Bool
  | VString _ -> Session_type.String
  | VUnit -> Session_type.Unit

let require_open ep =
  if ep.status <> Open then invalid_arg "endpoint is not open"

let retire ep =
  ep.status <- Abandoned;
  Queue.clear ep.inbox

let cancel session side =
  let local = endpoint session side in
  require_open local;
  retire local

let send session side value =
  let local = endpoint session side in
  let remote = endpoint session (peer side) in

  require_open local;

  match local.protocol with
  | Session_type.Send (a, next) ->
      if payload_type value <> a then
        invalid_arg "send: incorrect payload type";

      (match remote.status with
       | Open -> Queue.add value remote.inbox
       | Abandoned -> ()
       | Closing | Closed -> invalid_arg "send: peer is closing/closed");
      local.protocol <- next;
      side
  | _ -> invalid_arg "send: invalid protocol"

let receive session side =
  let local = endpoint session side in
  let remote = endpoint session (peer side) in

  require_open local;

  match local.protocol with
  | Session_type.Recv (a, next) ->
      if not (Queue.is_empty local.inbox) then (
        let value = Queue.peek local.inbox in

        if payload_type value <> a then
          invalid_arg "receive: incorrect payload type";

        ignore (Queue.take local.inbox);

        local.protocol <- next;

        Ready (value, side)
      ) else if remote.status = Abandoned then (
        retire local;
        Cancelled
      ) else
        Blocked
  | _ ->
      invalid_arg "receive: invalid protocol"

let close session side =
  let local = endpoint session side in
  let remote = endpoint session (peer side) in

  if local.protocol <> Session_type.End then
    invalid_arg "close: unfinished protocol";

  match local.status with
  | Closed | Abandoned -> invalid_arg "close: retired endpoint"
  | Open | Closing ->
      match remote.status with
      | Closing | Closed ->
          local.status <- Closed;
          Ready ()
      | Open ->
          if local.status = Open then (
            local.status <- Closing;
            Pending
          ) else
            Blocked
      | Abandoned ->
          retire local;
          Cancelled
