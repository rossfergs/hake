open Ast
open Types

exception UnboundVariable of string
exception InvalidApplication of string
exception UnboundFunction of string

let unbound_function name = raise (UnboundFunction ("Unbound function " ^ name))

let invalid_application name =
  raise
    (InvalidApplication
       ("Variable " ^ name ^ " is not a function, it cannot be applied"))

let rec infer_expr (ctx_stack : Context.t list) (expr : expr) =
  match expr with
  | Int _ -> (Int, ctx_stack)
  | Float _ -> (Float, ctx_stack)
  | String _ -> (String, ctx_stack)
  | Name name -> infer_var_expr ctx_stack name
  | Application (name, params) -> infer_application ctx_stack name params
  | Add (l, r) | Sub (l, r) | Mult (l, r) | Div (l, r) | Eq (l, r) ->
      infer_bop ctx_stack l r

and infer_application ctx_stack name params =
  match Context.get_type_from_context_stack name ctx_stack with
  | None -> unbound_function name
  | Some (Function _) -> Futil.todo ()
  | _ -> invalid_application name

and infer_var_expr ctx_stack name =
  match Context.get_type_from_context_stack name ctx_stack with
  | None -> raise (UnboundVariable ("Unbound variable " ^ name))
  | Some ty -> (ty, ctx_stack)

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

let rec infer_toplevel (ctx_stack : Context.t list)
    (statements : statement list) =
  match statements with
  | [] -> ctx_stack
  | Func { name; params; body } :: ss -> Futil.todo ()
  | Var (name, expr) :: ss ->
      let new_ctx_stack = infer_var ctx_stack name expr in
      infer_toplevel new_ctx_stack ss
  | _ -> raise (Failure "unexpected statement type")

and infer_var ctx_stack name expr =
  let expr_ty, ctx_stack' = infer_expr ctx_stack expr in
  Context.add_to_current_context ctx_stack' name expr_ty

(*
  Type inference on statements:
    we need to track the types of unannotated variables and functions
  
    variables are simple enough ( hopefully :) ), just infer the type of the expression and assign that variables name to the current scope

    functions are more complicated, cause they have a parameters (unannotated) and a return type to track
    
    heres my plan:
      when we are parsing a function, add a new context to the stack, 
      in this context we add a return typevar and a typevar for each parameter

*)
