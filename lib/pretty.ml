open Syntax

let payload_type = function
  | Session_type.Int -> "Int"
  | Session_type.Bool -> "Bool"
  | Session_type.String -> "String"
  | Session_type.Unit -> "Unit"

let rec protocol = function
  | Session_type.End ->
      "End"
  | Session_type.Send (a, s) ->
      "!" ^ payload_type a ^ "." ^ protocol s
  | Session_type.Recv (a, s) ->
      "?" ^ payload_type a ^ "." ^ protocol s

let rec ty = function
  | TInt -> "Int"
  | TBool -> "Bool"
  | TString -> "String"
  | TUnit -> "Unit"
  | TEndpoint s ->
      "Endpoint(" ^ protocol s ^ ")"
  | TPair (t1, t2) ->
      "(" ^ ty t1 ^ " * " ^ ty t2 ^ ")"

let type_error =
  let open Typing in
  function
  | Unbound_var x ->
      "unbound variable: " ^ x
  | Unknown_func f ->
      "unknown function: " ^ f
  | Type_mismatch (expected, actual) ->
      "expected " ^ ty expected
      ^ ", got " ^ ty actual
  | Expected_pair t ->
      "expected pair, got " ^ ty t
  | Dup_binding x ->
      "duplicate binding: " ^ x
  | Expected_endpoint t ->
      "expected endpoint, got " ^ ty t
  | Invalid_op (op, s) ->
      op ^ " is invalid for protocol " ^ protocol s
  | Dup_func f ->
      "duplicate function: " ^ f
  | Already_consumed x ->
      "resource already consumed: " ^ x
  | Unused_resource x ->
      "unused resource: " ^ x
  | Branch_ownership_mismatch ->
      "conditional branches leave different ownership states"
  | Recursive_func f ->
      "recursive function: " ^ f

let rec expr = function
  | Int n -> string_of_int n
  | Bool b -> string_of_bool b
  | String s -> Printf.sprintf "%S" s
  | Unit -> "()"
  | Var x -> x
  | Pair (e1, e2) ->
      "(" ^ expr e1 ^ ", " ^ expr e2 ^ ")"
  | Let (x, e1, e2) ->
      "let " ^ x ^ " = (" ^ expr e1 ^ ") in\n"
      ^ expr e2
  | LetPair (x, y, e1, e2) ->
      "let (" ^ x ^ ", " ^ y ^ ") = ("
      ^ expr e1 ^ ") in\n" ^ expr e2
  | If (cond, e1, e2) ->
      "if (" ^ expr cond ^ ") then ("
      ^ expr e1 ^ ") else (" ^ expr e2 ^ ")"
  | Call (f, arg) ->
      f ^ "(" ^ expr arg ^ ")"
  | Send (c, v) ->
      "send(" ^ expr c ^ ", " ^ expr v ^ ")"
  | Receive c ->
      "receive(" ^ expr c ^ ")"
  | Close c ->
      "close(" ^ expr c ^ ")"
  | Cancel c ->
      "cancel(" ^ expr c ^ ")"

let func (f : func) =
  "let " ^ f.name
  ^ " (" ^ f.param ^ " : " ^ ty f.param_ty ^ ")"
  ^ " : " ^ ty f.return_ty ^ " =\n"
  ^ expr f.body

let program (p : program) =
  String.concat "\n\n" (List.map func p.functions)

let side = function
  | Runtime.A -> "A"
  | Runtime.B -> "B"

let payload = function
  | Runtime.VInt n -> string_of_int n
  | Runtime.VBool b -> string_of_bool b
  | Runtime.VString s -> Printf.sprintf "%S" s
  | Runtime.VUnit -> "()"

let rec value = function
  | Eval.VInt n -> string_of_int n
  | Eval.VBool b -> string_of_bool b
  | Eval.VString s -> Printf.sprintf "%S" s
  | Eval.VUnit -> "()"
  | Eval.VEndpoint s ->
      "Endpoint(" ^ side s ^ ")"
  | Eval.VPair (v1, v2) ->
      "(" ^ value v1 ^ ", " ^ value v2 ^ ")"

let event = function
  | Eval.Sent (v, Eval.Enqueued) ->
      "send " ^ payload v ^ " (enqueued)"
  | Eval.Sent (v, Eval.Discarded) ->
      "send " ^ payload v ^ " (discarded)"
  | Eval.Received v ->
      "receive " ^ payload v
  | Eval.CloseStarted ->
      "close initiated"
  | Eval.Closed ->
      "close completed"
  | Eval.CancelledEndpoint ->
      "cancel endpoint"
  | Eval.ObservedCancellation Eval.ReceiveOp ->
      "receive: Cancelled"
  | Eval.ObservedCancellation Eval.CloseOp ->
      "close: Cancelled"

let process_result = function
  | Eval.Running -> "Running"
  | Eval.Returned v -> "Returned " ^ value v
  | Eval.Cancelled -> "Cancelled"

let termination = function
  | Eval.Completed -> "Completed"
  | Eval.Stuck -> "Stuck"
  | Eval.RoundLimit -> "Round limit exceeded"
