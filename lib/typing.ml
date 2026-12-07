open Syntax

type env = (name * ty) list

type type_error =
  | Unbound_var of name
  | Unknown_func of name
  | Type_mismatch of ty * ty
  | Expected_pair of ty
  | Dup_binding of name
  | Expected_endpoint of ty
  | Invalid_op of string * Session_type.t
  | Dup_func of name

let ( let* ) r f = Result.bind r f

let lookup (env : env) x =
  match List.assoc_opt x env with
  | Some t -> Ok t
  | None -> Error (Unbound_var x)

let extend (env : env) x t : env =
  (x, t) :: env

let expect expected actual =
  if expected = actual then Ok ()
  else Error (Type_mismatch (expected, actual))

let lookup_function (functions : func list) f =
  match List.find_opt (fun (fn : func) -> fn.name = f) functions with
  | Some fn -> Ok fn
  | None -> Error (Unknown_func f)

let payload_ty = function
  | Session_type.Int -> TInt
  | Session_type.Bool -> TBool
  | Session_type.String -> TString
  | Session_type.Unit -> TUnit

let expect_endpoint = function
  | TEndpoint s -> Ok s
  | t -> Error (Expected_endpoint t)

let rec infer functions env e =
  match e with
  | Int _ -> Ok TInt

  | Bool _ -> Ok TBool

  | String _ -> Ok TString

  | Unit -> Ok TUnit

  | Var x -> lookup env x

  | Pair (e1, e2) ->
      let* t1 = infer functions env e1 in
      let* t2 = infer functions env e2 in
      Ok (TPair (t1, t2))

  | Let (x, e1, e2) ->
      let* t1 = infer functions env e1 in
      infer functions (extend env x t1) e2

  | LetPair (x, y, e1, e2) ->
      if x = y then Error (Dup_binding x)
      else
        let* t = infer functions env e1 in
        (match t with
         | TPair (t1, t2) ->
             let env' = extend (extend env x t1) y t2 in
             infer functions env' e2
         | _ -> Error (Expected_pair t))

  | If (cond, e1, e2) ->
      let* tc = infer functions env cond in
      let* () = expect TBool tc in
      let* t1 = infer functions env e1 in
      let* t2 = infer functions env e2 in
      let* () = expect t1 t2 in
      Ok t1

  | Call (f, arg) ->
      let* fn = lookup_function functions f in
      let* t = infer functions env arg in
      let* () = expect fn.param_ty t in
      Ok fn.return_ty

  | Send (c, v) ->
      let* tc = infer functions env c in
      let* s = expect_endpoint tc in
      (match s with
        | Session_type.Send (a, s') ->
            let* tv = infer functions env v in
            let* () = expect (payload_ty a) tv in
            Ok (TEndpoint s')
        | _ ->
          Error (Invalid_op ("send", s)))
  | Receive c ->
      let* tc = infer functions env c in
      let* s = expect_endpoint tc in
      (match s with
       | Session_type.Recv (a, s') ->
           Ok (TPair (payload_ty a, TEndpoint s'))
       | _ ->
           Error (Invalid_op ("receive", s)))
  | Close c ->
      let* tc = infer functions env c in
      let* s = expect_endpoint tc in
      (match s with
       | Session_type.End ->
           Ok TUnit
       | _ ->
           Error (Invalid_op ("close", s)))
  | Cancel c ->
      let* tc = infer functions env c in
      let* _ = expect_endpoint tc in
      Ok TUnit

let typecheck ?(functions = []) ?(env = []) e =
  infer functions env e

let check_func functions (f : func) =
  let env = [f.param, f.param_ty] in
  let* t = infer functions env f.body in
  expect f.return_ty t

let check_entry functions name protocol =
  let* f = lookup_function functions name in
  let* () = expect (TEndpoint protocol) f.param_ty in
  expect TUnit f.return_ty

let check_program (p : program) =
  let rec check_all seen = function
    | [] -> Ok ()
    | (f : func) :: rest ->
        if List.mem f.name seen then
          Error (Dup_func f.name)
        else
          let* () = check_func p.functions f in
          check_all (f.name :: seen) rest
  in

  let* () = check_all [] p.functions in

  let* () =
    check_entry p.functions p.sender p.protocol
  in

  check_entry p.functions p.receiver
    (Session_type.dual p.protocol)
