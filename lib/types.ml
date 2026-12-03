open Futil.String_map

exception UnboundVariable of string
exception TypeError of string

(* TypeVar's int is for identifier, and will be used to track individual type vars *)

(** Type to represent types *)
type t =
  | Int
  | Float
  | String
  | Function of { params : t list; return : t }
  | TypeVar of int

let rec string_of_type = function
  | Int -> "Int"
  | Float -> "Float"
  | String -> "String"
  | Function { params; return } ->
      Printf.sprintf "Function { %s -> %s } "
        (String.concat " " (List.map string_of_type params))
        (string_of_type return)
  | TypeVar i -> Printf.sprintf "'%c" (char_of_int (i + Char.code 'a'))

let type_mismatch tyl tyr =
  let message =
    Printf.sprintf "Type Mismatch: %s and %s" (string_of_type tyl)
      (string_of_type tyr)
  in
  raise (TypeError message)

let unexpected_return_type expected actual =
  match (expected, actual) with
  | Some ty, None ->
      raise
        (TypeError
           (Printf.sprintf
              "Function was expected to return %s, but returns nothing"
              (string_of_type ty)))
  | None, Some ty ->
      raise
        (TypeError
           (Printf.sprintf
              "Function was expected to return nothing, but returns %s"
              (string_of_type ty)))
  | Some exp, Some act ->
      raise
        (TypeError
           (Printf.sprintf "Function was expected to return %s, but returns %s"
              (string_of_type exp) (string_of_type act)))
  | None, None -> raise (Invalid_argument "unexpected_return_type")

let make_type_vars_pairs params =
  let type_vars =
    Futil.(Char.code 'a' -- (Char.code 'a' + List.length params))
    |> List.map (fun i -> Printf.sprintf "'%c")
  in
  List.combine params type_vars

let is_type_var = function TypeVar _ -> true | _ -> false
