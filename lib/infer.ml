open Ast
open Types

let rec infer_expr (ctx_stack : Context.t list) (expr : expr) =
  match expr with
  | Int _ -> Int
  | Float _ -> Float
  | String _ -> String
  | Name name -> infer_var_expr ctx_stack name
  | Application _ | Add _ | Sub _ | Mult _ | Div _ | Eq _ -> Futil.todo ()

and infer_var_expr ctx name =
  match Context.get_type_from_context_stack name ctx with
  | None -> raise (UnboundVariable ("Unbound variable " ^ name))
  | Some ty -> ty

and infer_bop (ctx_stack : Context.t list) (left : expr) (right : expr) =
  let tyl = infer_expr ctx_stack left in
  let tyr = infer_expr ctx_stack right in
  if tyl != tyr then type_mismatch tyl tyr else tyl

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
  let expr_ty = infer_expr ctx_stack expr in
  Context.add_to_current_context ctx_stack name expr_ty

(*
  How to approach this problem?

  a function needs scope annotated with it, so that we know enough info while compiling
  how should we do this?
    > at parsing time?
    > after parse time?

  i think during parsing.
  at parse time we could call an infer function, which creates a map
  of strings to types, that we attatch to the function
  !> Does this need to be done at the toplevel?
     I dont think so, but how can we have a nested context tracked at parse time?
     with a global mutating context stack? at the time of parsing we
     can nest the context by one, infer the context/types of the current function
     and at the end attach it to the function as an annotation, then we 
     unnest the context stack

  params are unannotated, so they require to be set as a type varaiable
    -> well call them, 'a, 'b, 'c .. 'z while their types are not known

  when we encounter a var statement, we infer its type, if in the example of
    `
      var name = oneOfTheParams
    `
    name will be bound to the same typevar as oneOfTheParams
    so if oneOfTheParams is of TypeVar 1, then so is name within the context

    if for any TypeVar n, if its type is deducted, then we 
    update all instances of TypeVar n to the deduced type


  when we encounter a func statement, we infer its type, if in the example of

*)

(** Infers a type for a given in and adds it to the context refers to *)
and infer_body ctx body =
  let check_against_return_type expected actual =
    match (expected, actual) with
    | (Some _, Some _ | None, None) when expected = actual -> exp
    | _, _ -> unexpected_return_type expected actual
  in
  let rec impl ctx param_vars return_type = function
    | [] -> ctx
    | Var _ :: _ | Func _ :: _ | Return _ :: _ -> Futil.todo ()
    | s :: ss ->
        let new_ctx = infer_statement ctx s in
        impl new_ctx param_vars return_type ss
  in
  impl ctx params_and_type_vars body

and infer_statement ctx (statement : statement) =
  match statement with
  | Var (name, expr) -> infer_var ctx name expr
  | Func { name; params; body } -> infer_func ctx name params body
  | Return _ -> Futil.todo ()
