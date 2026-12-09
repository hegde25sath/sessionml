open Syntax

let protocol =
  Session_type.(
    Send (Int,
      Send (Int,
        Send (Bool, End)))
  )

let sender : func = {
  name = "sender";
  param = "c";
  param_ty = TEndpoint protocol;
  return_ty = TUnit;
  body =
    Let ("c1", Send (Var "c", Int 10),
      Let ("c2", Send (Var "c1", Int 20),
        Let ("c3", Send (Var "c2", Bool true),
          Close (Var "c3"))));
}

let receiver : func = {
  name = "receiver";
  param = "c";
  param_ty =
    TEndpoint (Session_type.dual protocol);
  return_ty = TUnit;
  body =
    LetPair ("x", "c1", Receive (Var "c"),
      LetPair ("y", "c2", Receive (Var "c1"),
        LetPair ("z", "c3", Receive (Var "c2"),
          Close (Var "c3"))));
}

let normal : program = {
  functions = [sender; receiver];
  protocol = protocol;
  sender = "sender";
  receiver = "receiver";
}

let abandoning_sender : func = {
  sender with
  body =
    Let ("c1", Send (Var "c", Int 10),
      Let ("c2", Send (Var "c1", Int 20),
        Unit));
}

(* linear: reject   affine: accept *)
(* cancellation needs to be inserted *)
let abandon : program = {
  normal with
  functions = [abandoning_sender; receiver];
}

let explicitly_cancelling_sender : func = {
  sender with
  body =
    Let ("c1", Send (Var "c", Int 10),
      Let ("c2", Send (Var "c1", Int 20),
        Cancel (Var "c2")));
}

(* cancellation consumes endpoint *)
let explicit_cancel : program = {
  normal with
  functions = [
    explicitly_cancelling_sender;
    receiver
  ];
}

let cancelling_receiver : func = {
  receiver with
  body = Cancel (Var "c");
}

let discard : program = {
  normal with
  functions = [sender; cancelling_receiver];
}

let wrong_payload_sender : func = {
  sender with
  body =
    Let ("c1", Send (Var "c", Bool true),
      Cancel (Var "c1"));
}

let wrong_payload : program = {
  normal with
  functions = [wrong_payload_sender; receiver];
}

let reusing_sender : func = {
  sender with
  body =
    Let ("c1", Send (Var "c", Int 10),
      Cancel (Var "c"));
}

let reuse : program = {
  normal with
  functions = [reusing_sender; receiver];
}

let rec delay n body =
  if n <= 0 then body
  else Let ("delay", Unit, delay (n - 1) body)

let delayed_receiver : func = {
  receiver with
  body = delay 12 receiver.body;
}

let drain : program = {
  normal with
  functions = [
    abandoning_sender;
    delayed_receiver;
  ];
}
