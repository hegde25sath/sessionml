type name = string

type ty =
  | TInt
  | TBool
  | TString
  | TUnit
  | TPair of ty * ty
  | TEndpoint of Session_type.t (* subject to different ownership rules *)

type expr =
  | Int of int
  | Bool of bool
  | String of string
  | Unit
  | Var of name
  | Pair of expr * expr
  | Let of name * expr * expr
  | LetPair of name * name * expr * expr
  | If of expr * expr * expr
  | Call of name * expr
  | Send of expr * expr
  | Receive of expr
  | Close of expr
  | Cancel of expr

(* funcs first-order, explicitly annotated*)
type func = {
  name : name;
  param : name;
  param_ty : ty;
  return_ty : ty;
  body : expr;
}

type program = {
  functions : func list;
  protocol : Session_type.t;
  sender : name;
  receiver: name;
}
