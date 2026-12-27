{ open Parser }

let digit = ['0'-'9']
let letter = ['a'-'z' 'A'-'Z' '_']
let number = (digit+ ('.' digit*)? | '.' digit+) (['e' 'E'] ['+' '-']? digit+)?

rule token = parse
  | [' ' '\t' '\r']+ | '#' [^ '\n']* { token lexbuf }
  | '\n' { Lexing.new_line lexbuf; token lexbuf }
  | "input" { INPUT }
  | "let" { LET }
  | "grad" { GRAD }
  | "wrt" { WRT }
  | "return" { RETURN }
  | letter (letter | digit | '\'')* as s { NAME s }
  | number as s {
      let f = float_of_string s in
      if not (Float.is_finite f) then failwith ("nonfinite literal: " ^ s);
      NUMBER f }
  | '=' { EQ }
  | ',' { COMMA }
  | '+' { PLUS }
  | '-' { MINUS }
  | '*' { TIMES }
  | '@' { MATMUL }
  | '[' { LBRACKET }
  | ']' { RBRACKET }
  | '(' { LPAREN }
  | ')' { RPAREN }
  | eof { EOF }
  | _ as c { failwith (Printf.sprintf "unexpected character %C" c) }
