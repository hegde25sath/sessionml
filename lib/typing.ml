open Syntax

type mode =
  | Linear
  | Affine

module NameSet = Set.Make (String)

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

let rec names = function
  | Int _
  | Bool _
  | String _
  | Unit -> []
  | Var x -> [x]
  | Pair (e1, e2)
  | Send (e1, e2) -> names e1 @ names e2
  | Let (x, e1, e2) -> x :: (names e1 @ names e2)
  | LetPair (x, y, e1, e2) -> x :: y :: (names e1 @ names e2)
  | If (cond, e1, e2) -> names cond @ names e1 @ names e2
  | Call (_, arg)
  | Receive arg
  | Close arg
  | Cancel arg ->names arg

let make_fresh used_names =
  let used =
    ref (
      List.fold_left
        (fun acc x -> NameSet.add x acc)
        NameSet.empty
        used_names
    )
  in
  let counter = ref 0 in
  let rec fresh () =
    let x = "__sessionml" ^ string_of_int !counter in
    incr counter;

    if NameSet.mem x !used then
      fresh ()
    else (
      used := NameSet.add x !used;
      x
    )
  in
  fresh

let rec dispose fresh x t =
  match t with
  | TEndpoint _ -> Cancel (Var x)
  | TPair (t1, t2) when is_resource t ->
      let left = fresh () in
      let right = fresh () in
      let ignored = fresh () in

      let dispose_left =
        dispose fresh left t1
      in

      let dispose_right =
        dispose fresh right t2
      in

      LetPair (left, right, Var x,
        Let (ignored, dispose_left,
          dispose_right))
  | _ -> Unit

let insert_cleanup fresh x t body =
  let result = fresh () in
  let ignored = fresh () in

  Let (result, body,
    Let (ignored, dispose fresh x t,
      Var result))

let leave_scope mode fresh (env : ownership_env) body =
  match env with
  | (x, Owned t) :: rest ->
      (match mode with
       | Linear -> Error (Unused_resource x)
       | Affine ->
           let body' = insert_cleanup fresh x t body in
           Ok (rest, body'))
  | (_, Unrestricted _) :: rest
  | (_, Consumed _) :: rest -> Ok (rest, body)
  | [] -> invalid_arg "leave_scope: empty environment"

let rec infer mode fresh functions env e =
  match e with
  | Int n ->
      Ok (TInt, env, Int n)
  | Bool b ->
      Ok (TBool, env, Bool b)
  | String s ->
      Ok (TString, env, String s)
  | Unit ->
      Ok (TUnit, env, Unit)
  | Var x ->
      let* (t, env') = take x env in
      Ok (t, env', Var x)
  | Pair (e1, e2) ->
      let* (t1, env1, e1') = infer mode fresh functions env e1 in
      let* (t2, env2, e2') = infer mode fresh functions env1 e2 in
      Ok (TPair (t1, t2), env2, Pair (e1', e2'))
  | Let (x, e1, e2) ->
      let* (t1, env1, e1') = infer mode fresh functions env e1 in
      let env2 = extend env1 x t1 in
      let* (t2, env3, e2') = infer mode fresh functions env2 e2 in
      let* (env4, e2'') = leave_scope mode fresh env3 e2' in
      Ok (t2, env4, Let (x, e1', e2''))
  | LetPair (x, y, e1, e2) ->
      if x = y then
        Error (Dup_binding x)
      else
        let* (t, env1, e1') = infer mode fresh functions env e1 in
        (match t with
         | TPair (t1, t2) ->
             let env2 = extend (extend env1 x t1) y t2 in
             let* (t3, env3, e2') = infer mode fresh functions env2 e2 in
             let* (env4, e2'') = leave_scope mode fresh env3 e2' in
             let* (env5, e2''') = leave_scope mode fresh env4 e2'' in
             Ok (t3, env5, LetPair (x, y, e1', e2'''))
         | _ -> Error (Expected_pair t))
  | If (cond, e1, e2) ->
      let* (tc, env1, cond') = infer mode fresh functions env cond in
      let* () = expect TBool tc in
      let* (t1, env2, e1') = infer mode fresh functions env1 e1 in
      let* (t2, env3, e2') = infer mode fresh functions env1 e2 in
      let* () = expect t1 t2 in
      if env2 = env3 then
        Ok (t1, env2, If (cond', e1', e2'))
      else
        Error Branch_ownership_mismatch
  | Call (f, arg) ->
      let* fn = lookup_function functions f in
      let* (t, env1, arg') = infer mode fresh functions env arg in
      let* () = expect fn.param_ty t in
      Ok (fn.return_ty, env1, Call (f, arg'))
  | Send (c, v) ->
      let* (tc, env1, c') = infer mode fresh functions env c in
      let* s = expect_endpoint tc in
      (match s with
       | Session_type.Send (a, s') ->
           let* (tv, env2, v') = infer mode fresh functions env1 v in
           let* () = expect (payload_ty a) tv in
           Ok (TEndpoint s', env2, Send (c', v'))
       | _ -> Error (Invalid_op ("send", s)))
  | Receive c ->
      let* (tc, env1, c') = infer mode fresh functions env c in
      let* s = expect_endpoint tc in
      (match s with
       | Session_type.Recv (a, s') ->
           Ok (
             TPair (payload_ty a, TEndpoint s'),
             env1,
             Receive c'
           )
       | _ -> Error (Invalid_op ("receive", s)))
  | Close c ->
      let* (tc, env1, c') = infer mode fresh functions env c in
      let* s = expect_endpoint tc in
      (match s with
       | Session_type.End -> Ok (TUnit, env1, Close c')
       | _ -> Error (Invalid_op ("close", s)))
  | Cancel c ->
      let* (tc, env1, c') = infer mode fresh functions env c in
      let* _ = expect_endpoint tc in
      Ok (TUnit, env1, Cancel c')

let typecheck ?(functions = []) ?(env = []) e =
  let fresh = make_fresh (List.map fst env @ names e) in
  let* (t, env', _) = infer Linear fresh functions (initial_env env) e in
  let* () = ensure_consumed env' in
  Ok t

let elaborate_func mode functions (f : func) =
  let fresh = make_fresh (f.param :: names f.body) in
  let env = initial_env [f.param, f.param_ty] in
  let* (t, env', body') = infer mode fresh functions env f.body in
  let* () = expect f.return_ty t in
  let* (_, body'') = leave_scope mode fresh env' body' in
  Ok { f with body = body'' }

let check_func functions (f : func) =
  let* _ = elaborate_func Linear functions f in
  Ok ()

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

let elaborate_program mode (p : program) =
  let rec check_unique seen = function
    | [] -> Ok ()
    | (f : func) :: rest ->
        if NameSet.mem f.name seen then
          Error (Dup_func f.name)
        else
          check_unique (NameSet.add f.name seen) rest
  in
  let rec elaborate_all = function
    | [] -> Ok []
    | f :: rest ->
        let* f' = elaborate_func mode p.functions f in
        let* rest' = elaborate_all rest in
        Ok (f' :: rest')
  in
  let* () = check_unique NameSet.empty p.functions in
  let* () = check_entry p.functions p.sender p.protocol in
  let* () = check_entry p.functions p.receiver (Session_type.dual p.protocol) in
  let* functions' = elaborate_all p.functions in
  let* () = check_acyclic p.functions in
  Ok { p with functions = functions' }

let check_program p =
  let* _ = elaborate_program Linear p in
  Ok ()

let elaborate mode p =
  let* p' = elaborate_program mode p in
  match mode with
  | Linear -> Ok (Core.Program p')
  | Affine ->
      let* () = check_program p' in
      Ok (Core.Program p')
