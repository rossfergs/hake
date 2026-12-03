type expr =
  | Name of string
  | Application of string * expr list
  | Int of int
  | String of string
  | Float of float
  | Add of expr * expr
  | Sub of expr * expr
  | Mult of expr * expr
  | Div of expr * expr
  | Eq of expr * expr

type statement =
  | Var of string * expr
  | Func of {
      name : string;
      params : string list;
      body : statement list;
      type_anno : Context.t;
    }
  | Return of expr option

type prog = statement list
