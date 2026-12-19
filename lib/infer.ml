open Ast
open Types

let log = Futil.Logging.log ~min_level:`debug ~tag:__MODULE__
let unbound_function name = raise (TypeError ("Unbound function " ^ name))

let invalid_application name =
  raise
    (TypeError ("Variable " ^ name ^ " is not a function, it cannot be applied"))

let param_mismatch name given expected =
  raise
    (TypeError
       (Printf.sprintf "Function %s expects %d arguments but was given %d" name
          (List.length given) (List.length expected)))

let get_type_of_application name given params return =
  (* checking applications:
    iterate through the exprs and types
    if the params type is a typevar
   *)
  let open Futil.Int_map in
  log `debug (Printf.sprintf "checking params for function %s" name);
  let tv_map : Types.t Futil.Int_map.t = empty in
  let rec impl gvn prms m =
    match (gvn, prms) with
    | [], [] -> m
    | _, [] | [], _ -> param_mismatch name given params
    | TypeVar _ :: _, _ -> raise (Failure "TypeVar shouldn't be here 1")
    | g :: gs, TypeVar id :: ps -> check_typevar g id gs ps m
    | g :: gs, p :: ps when g != p -> type_mismatch g p
    | _ :: gs, _ :: ps -> impl gs ps m
  and check_typevar ty id es ts m =
    match find_opt id m with
    | None -> impl ts es (add id ty m)
    | Some typ when ty != typ -> type_mismatch ty typ
    | Some typ when is_type_var ty ->
        raise (Failure "TypeVar shouldn't be here 2")
    | Some _ -> impl es ts m
  in
  match return with
  | TypeVar id -> (
      log `debug (Printf.sprintf "getting return type for function %s" name);
      match find_opt id (impl given params tv_map) with
      | None -> raise (Failure "Return type not bound for function application")
      | Some ty -> ty)
  | _ -> return

let infer_var_expr ctx_stack name =
  match Context.get_type_from_context_stack name ctx_stack with
  | None -> raise (TypeError ("Unbound variable " ^ name))
  | Some ty -> (ty, ctx_stack)

let rec infer_expr (ctx_stack : Context.t list) (expr : expr) =
  match expr with
  | Int _ -> (Int, ctx_stack)
  | Float _ -> (Float, ctx_stack)
  | String _ -> (String, ctx_stack)
  | Name name -> infer_var_expr ctx_stack name
  | Application (name, params) -> infer_application ctx_stack name params
  | Add (l, r) | Sub (l, r) | Mult (l, r) | Div (l, r) | Eq (l, r) ->
      infer_bop ctx_stack l r

and infer_bop (ctx_stack : Context.t list) (left : expr) (right : expr) =
  let tyl, ctx_stack' = infer_expr ctx_stack left in
  let tyr, ctx_stack'' = infer_expr ctx_stack' right in
  match (tyl, tyr) with
  | _, TypeVar id ->
      let new_ctx = Context.update_type_var ctx_stack'' id tyl in
      (tyl, new_ctx)
  | TypeVar id, _ ->
      let new_ctx = Context.update_type_var ctx_stack'' id tyr in
      (tyr, new_ctx)
  | _, _ when tyl = tyr -> (tyl, ctx_stack'')
  | _ -> type_mismatch tyl tyr

and infer_application ctx_stack name params =
  match Context.get_type_from_context_stack name ctx_stack with
  | None -> unbound_function name
  | Some (Function { params = param_tys; return }) ->
      let param_exp_tys, ctxs =
        params |> List.map (fun p -> infer_expr ctx_stack p) |> List.split
      in
      let ctx_out = if List.is_empty ctxs then ctx_stack else List.hd ctxs in
      (get_type_of_application name param_exp_tys param_tys return, ctx_out)
  | _ -> invalid_application name

let infer_var ctx_stack name expr =
  let expr_ty, ctx_stack' = infer_expr ctx_stack expr in
  Context.add_to_current_context ctx_stack' name expr_ty

let infer_function_definition ctx_stack name params body = Futil.todo ()

(*
  Type inference on statements:
    we need to track the types of unannotated variables and functions

    variables are simple enough ( hopefully :) ), just infer the type of the expression and assign that variables name to the current scope

    functions are more complicated, cause they have a parameters (unannotated) and a return type to track

    heres my plan:
      when we are parsing a function, add a new context to the stack, 
      in this context we add a return typevar and a typevar for each parameter

*)
