type t = Types.t Futil.String_map.t
(** Type to represent typing context *)

(** An empty map for the type context *)
let init_context = Futil.String_map.empty

(** An inital value for the context stack *)
let init_stack = [ init_context ]

(** Binds name to type in a given context *)
let add ctx name ty = Futil.String_map.add name ty ctx

(** Adds a new empty context onto a context stack *)
let push_empty cs = init_context :: cs

(** find the type binding for name in given context stack *)
let get_type_from_context_stack name cs =
  try
    let matching_ctx = List.find (Futil.String_map.mem name) cs in
    let ty = Futil.String_map.find name matching_ctx in
    Some ty
  with Not_found -> None

(** function to update a typevar reference *)
let update_type_var context_stack ty_var_id ty =
  let rec update_type_vars ctx =
    let open Types in
    let name_update_pairs =
      Futil.String_map.to_list ctx
      |> List.filter_map (fun (n, t) ->
          if t = TypeVar ty_var_id then Some (n, ty) else None)
    in
    Futil.String_map.add_list name_update_pairs ctx
  in
  List.map update_type_vars context_stack

(** Binds a type to a name in the current context of a context stack *)
let add_to_current_context (cs : t list) (name : string) (ty : Types.t) : t list
    =
  match cs with
  | ctx :: rem -> add ctx name ty :: rem
  | [] -> raise (Invalid_argument "Empty list given to add_to_current_context")
