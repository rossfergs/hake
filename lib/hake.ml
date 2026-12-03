open Lexing

module Test_utils = struct
  let read_file filename = Futil.read_lines_concat filename
end

exception ParserFail of string

let log = Futil.Logging.log ~min_level:`info ~tag:"HAKE!"
let colnum pos = pos.pos_cnum - pos.pos_bol - 1

let pos_string pos =
  let l = string_of_int pos.pos_lnum and c = string_of_int (colnum pos + 1) in
  "line " ^ l ^ ", column " ^ c

let is_empty input_string = String.equal (String.trim input_string) String.empty

(** Create an AST for the input string if possible *)
let parse_program ~filename input_string =
  (* return an empty list if the input is empty *)
  if is_empty input_string then
    let () = log `warning (Printf.sprintf "%s: Empty input!" filename) in
    []
  else
    let lexbuf = Lexing.from_string input_string in
    try
      let statements = Parser.prog Lexer.read_wrap lexbuf in
      Indent.reset ();
      statements
    with Parser.Error ->
      Indent.reset ();
      raise (ParserFail ("Parse error at " ^ pos_string lexbuf.lex_curr_p))

let interpret filename =
  let file_contents = Futil.read_lines_concat filename in
  let ast = parse_program ~filename file_contents in
  Interpreter.interpret ast
