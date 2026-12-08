open Syntax

type env = (name * ty) list

type binding =
  | Unrestricted of ty
  | Owned of ty
  | Consumed of ty

type ownership_env = (name * binding) list

type type_error =
  | Unbound_var of name
  | Unknown_func of name
  | Type_mismatch of ty * ty
  | Expected_pair of ty
  | Dup_binding of name
  | Expected_endpoint of ty
  | Invalid_op of string * Session_type.t
  | Dup_func of name
  | Already_consumed of name
  | Unused_resource of name
  | Branch_ownership_mismatch
  | Recursive_func of name

let ( let* ) r f = Result.bind r f

let rec is_resource = function
  | TEndpoint _ -> true
  | TPair (t1, t2) ->
      is_resource t1 || is_resource t2
  | _ -> false

let make_binding t =
  if is_resource t then Owned t
  else Unrestricted t

let extend (env : ownership_env) x t : ownership_env =
  (x, make_binding t) :: env

let initial_env (env : env) : ownership_env =
  List.map (fun (x, t) -> x, make_binding t) env

let rec take x (env : ownership_env) =
  match env with
  | [] ->
      Error (Unbound_var x)
  | (y, b) :: rest when x = y ->
      (match b with
       | Unrestricted t ->
           Ok (t, env)
       | Owned t ->
           Ok (t, (y, Consumed t) :: rest)
       | Consumed _ ->
           Error (Already_consumed x))
  | binding :: rest ->
      let* (t, rest') = take x rest in
      Ok (t, binding :: rest')

let leave_scope (env : ownership_env) =
  match env with
  | (x, Owned _) :: _ ->
      Error (Unused_resource x)
  | (_, Unrestricted _) :: rest
  | (_, Consumed _) :: rest ->
      Ok rest
  | [] ->
      invalid_arg "leave_scope: empty environment"

let rec ensure_consumed (env : ownership_env) =
  match env with
  | [] -> Ok ()
  | (x, Owned _) :: _ ->
      Error (Unused_resource x)
  | _ :: rest ->
      ensure_consumed rest

let expect expected actual =
  if expected = actual then Ok ()
  else Error (Type_mismatch (expected, actual))

let lookup_function (functions : func list) f =
  match List.find_opt
    (fun (fn : func) -> fn.name = f) functions
  with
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
  | Int _ -> Ok (TInt, env)
  | Bool _ -> Ok (TBool, env)
  | String _ -> Ok (TString, env)
  | Unit -> Ok (TUnit, env)
  | Var x -> take x env
  | Pair (e1, e2) ->
      let* (t1, env1) = infer functions env e1 in
      let* (t2, env2) = infer functions env1 e2 in
      Ok (TPair (t1, t2), env2)
  | Let (x, e1, e2) ->
      let* (t1, env1) = infer functions env e1 in
      let env2 = extend env1 x t1 in
      let* (t2, env3) = infer functions env2 e2 in
      let* env4 = leave_scope env3 in
      Ok (t2, env4)
  | LetPair (x, y, e1, e2) ->
      if x = y then Error (Dup_binding x)
      else
        let* (t, env1) = infer functions env e1 in
        (match t with
         | TPair (t1, t2) ->
             let env2 = extend (extend env1 x t1) y t2 in
             let* (t3, env3) = infer functions env2 e2 in
             let* env4 = leave_scope env3 in
             let* env5 = leave_scope env4 in
             Ok (t3, env5)
         | _ -> Error (Expected_pair t))
  | If (cond, e1, e2) ->
      let* (tc, env1) = infer functions env cond in
      let* () = expect TBool tc in
      let* (t1, env2) = infer functions env1 e1 in
      let* (t2, env3) = infer functions env1 e2 in
      let* () = expect t1 t2 in
      if env2 = env3 then Ok (t1, env2)
      else Error Branch_ownership_mismatch
  | Call (f, arg) ->
      let* fn = lookup_function functions f in
      let* (t, env1) = infer functions env arg in
      let* () = expect fn.param_ty t in
      Ok (fn.return_ty, env1)
  | Send (c, v) ->
      let* (tc, env1) = infer functions env c in
      let* s = expect_endpoint tc in
      (match s with
        | Session_type.Send (a, s') ->
            let* (tv, env2) = infer functions env1 v in
            let* () = expect (payload_ty a) tv in
            Ok (TEndpoint s', env2)
        | _ ->
          Error (Invalid_op ("send", s)))
  | Receive c ->
      let* (tc, env1) = infer functions env c in
      let* s = expect_endpoint tc in
      (match s with
       | Session_type.Recv (a, s') ->
           Ok (TPair (payload_ty a, TEndpoint s'), env1)
       | _ ->
           Error (Invalid_op ("receive", s)))
  | Close c ->
      let* (tc, env1) = infer functions env c in
      let* s = expect_endpoint tc in
      (match s with
       | Session_type.End ->
           Ok (TUnit, env1)
       | _ ->
           Error (Invalid_op ("close", s)))
  | Cancel c ->
      let* (tc, env1) = infer functions env c in
      let* _ = expect_endpoint tc in
      Ok (TUnit, env1)

let typecheck ?(functions = []) ?(env = []) e =
  let* (t, env') = infer functions (initial_env env) e in
  let* () = ensure_consumed env' in
  Ok t

let check_func functions (f : func) =
  let env = initial_env [f.param, f.param_ty] in
  let* (t, env') = infer functions env f.body in
  let* () = expect f.return_ty t in
  ensure_consumed env'

let check_entry functions name protocol =
  let* f = lookup_function functions name in
  let* () = expect (TEndpoint protocol) f.param_ty in
  expect TUnit f.return_ty

let rec calls = function
  | Int _
  | Bool _
  | String _
  | Unit
  | Var _ -> []
  | Pair (e1, e2)
  | Let (_, e1, e2)
  | LetPair (_, _, e1, e2)
  | Send (e1, e2) ->
    calls e1 @ calls e2
  | If (cond, e1, e2) ->
    calls cond @ calls e1 @ calls e2
  | Receive e
  | Close e
  | Cancel e -> calls e
  | Call (f, arg) -> f :: calls arg

module NameSet = Set.Make (String)

let check_acyclic functions =
  let rec visit active checked f =
    if NameSet.mem f active then
      Error (Recursive_func f)
    else if NameSet.mem f checked then
      Ok checked
    else
      let* fn = lookup_function functions f in
      let active' = NameSet.add f active in
      let* checked' = visit_all active' checked (calls fn.body) in
      Ok (NameSet.add f checked')
  and visit_all active checked = function
    | [] -> Ok checked
    | f :: rest ->
      let* checked' = visit active checked f in
      visit_all active checked' rest
  in
  let names = List.map (fun (f : func) -> f.name) functions in
  let* _ = visit_all NameSet.empty NameSet.empty names in
  Ok ()

let check_program (p : program) =
  let rec check_unique seen = function
    | [] -> Ok ()
    | (f : func) :: rest ->
        if NameSet.mem f.name seen then
          Error (Dup_func f.name)
        else
          check_unique (NameSet.add f.name seen) rest
  in
  let rec check_all = function
    | [] -> Ok ()
    | f :: rest ->
        let* () = check_func p.functions f in
        check_all rest
  in
  let* () = check_unique NameSet.empty p.functions in
  let* () = check_entry p.functions p.sender p.protocol in
  let* () = check_entry p.functions p.receiver
      (Session_type.dual p.protocol)
  in
  let* () = check_all p.functions in
  check_acyclic p.functions

type mode =
  | Linear

let elaborate Linear p =
  let* () = check_program p in
  Ok (Core.Program p)
