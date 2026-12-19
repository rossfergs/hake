%{
open Ast
open Infer

let ctx_stack = ref Context.init_stack
%}

%token <int> Int
%token <float> Float
%token <string> String
%token <string> Name
%token Eq
%token Func
%token Var
%token Return
%token Mult
%token Plus
%token Minus
%token Div
%token Colon
%token LParen
%token RParen
%token Comma
%token Indent
%token Dedent
%token NLine
%token Eof
%left Eq
%left Plus Minus
%left Mult Div

%type <expr> expression
%type <statement> statement
%type <statement> toplevel

%start <statement list> prog
%%

prog:
  | NLine* ss = separated_list(NLine+, toplevel) Eof { ss }
  ;

eof_or_dedent:
  | Eof { () }
  | Dedent { () }
  ;

toplevel:
  | Var n = Name Eq e = expression {
      ctx_stack := infer_var !ctx_stack n e;
      Var(n, e)
    }
  | Func n = Name p = param_def Colon NLine Indent b = body eof_or_dedent {
      (* before the func is parsed we must add the params and return type to the context *)
      (* this means we need to have some name sanitisation for return types name to ensure the user doesnt overwrite it *)
      Func{ name = n; params = p; body = b; type_anno = Context.init_context }
    }
  ;

param_def:
  | LParen p = separated_list(Comma, Name) RParen {
      (* this rule is created in order to add the current params and return to the *)
      List.iter (p -> )
      p
    }
  ;

statement:
  | Return e = expression? {
      Return e
    }
  | s = toplevel { s }
  ;

body:
  | ss = separated_list(NLine+, statement) { ss }
  ;

expression:
  | le = expression Plus re = expression { Add (le, re) }
  | le = expression Minus re = expression { Sub (le, re) }
  | le = expression Mult re = expression { Mult (le, re) }
  | le = expression Div re = expression { Div (le, re) }
  | le = expression Eq re = expression { Eq (le, re) }
  | LParen e = expression RParen { e }
  | i = Int { Int i }
  | s = String { String s }
  | n = Name LParen args = separated_list(Comma, expression) RParen { Application (n, args) }
  | n = Name { Name n }
  | f = Float { Float f }
  ;

%%
