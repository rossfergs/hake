(** Tree walking interpreter for HAKE *)

let log = Futil.Logging.log ~min_level:`info ~tag:"HAKE"

type scope_elem

type scope = {
  current_scope : Ast.statement Futil.String_map.t;
  global_scope : Ast.statement Futil.String_map.t;
}
(** Represents scope in the tree walking interpreter *)

(** adds an expr to the global scope, accessible with a name, and returns the
    new scope *)
let add_to_global_scope scope name expr : scope =
  let new_global_scope = Futil.String_map.add name expr scope.global_scope in
  { global_scope = new_global_scope; current_scope = scope.current_scope }

(** adds an expr to the current scope, accessible with a name, and returns the
    new scope *)
let add_to_current_scope scope name expr : scope =
  let new_current_scope = Futil.String_map.add name expr scope.current_scope in
  { global_scope = scope.global_scope; current_scope = new_current_scope }

(** An instance of a new scope *)
let new_scope =
  {
    current_scope = Futil.String_map.empty;
    global_scope = Futil.String_map.empty;
  }

(** Interprets the meaning of a statement at the program level (this means that
    things interpreted here are added to the global scope) *)
let rec interpret_program statements scope =
  let open Ast in
  match statements with
  | Var (name, expr) :: ss -> interpret_program ss scope
  | Func { name; params; body } :: ss -> interpret_program ss scope
  | Return _ :: ss ->
      log `fatal "`return` statement not permitted at top-level!";
      exit 1
  | [] -> ()

let interpret ast = interpret_program ast new_scope
