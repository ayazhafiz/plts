%{
open Source
%}
%token INPUT LET GRAD WRT RETURN EQ COMMA PLUS MINUS TIMES LPAREN RPAREN EOF
%token MATMUL LBRACKET RBRACKET
%token <string> NAME
%token <float> NUMBER
%left PLUS MINUS
%left TIMES MATMUL
%start program
%type <Source.statement list * string list> program
%%
program:
  RETURN names EOF { [], $2 }
| statement program { let stmts, outputs = $2 in $1 :: stmts, outputs }
;
statement:
  INPUT NAME EQ literal { Input ($2, Value $4) }
| INPUT NAME shape { Input ($2, Shape ($3, None)) }
| INPUT NAME shape EQ LBRACKET values RBRACKET { Input ($2, Shape ($3, Some (Array.of_list $6))) }
| LET names EQ expr {
    match $2 with [name] -> Let (name, $4) | _ -> failwith "expected one name for an expression" }
| LET names EQ GRAD NAME WRT names { Grad ($2, $5, $7) }
;
shape:
  LBRACKET RBRACKET { [] }
| LBRACKET dimensions RBRACKET { $2 }
;
values:
  literal { [$1] }
| literal COMMA values { $1 :: $3 }
;
dimensions:
  NUMBER { [dimension $1] }
| NUMBER COMMA dimensions { dimension $1 :: $3 }
;
names:
  NAME { [$1] }
| NAME COMMA names { $1 :: $3 }
;
literal:
  NUMBER { $1 }
| MINUS NUMBER { -. $2 }
;
expr:
  NAME { fun lookup -> lookup $1 }
| NAME LPAREN expr RPAREN {
    let op = match $1 with
      | "relu" -> Tensor.relu | "positive" -> Tensor.positive | "transpose" -> Tensor.transpose
      | name -> failwith ("unknown unary operation: " ^ name) in
    fun lookup -> op ($3 lookup) }
| NAME LPAREN expr COMMA shape RPAREN {
    let op = match $1 with
      | "expand" -> Tensor.expand | "sum_to" -> Tensor.sum_to
      | name -> failwith ("unknown shape operation: " ^ name) in
    fun lookup -> op ($3 lookup) $5 }
| literal { fun _ -> Scalar.const $1 }
| LPAREN expr RPAREN { $2 }
| expr PLUS expr { fun lookup -> Scalar.add ($1 lookup) ($3 lookup) }
| expr MINUS expr { fun lookup -> Scalar.sub ($1 lookup) ($3 lookup) }
| expr TIMES expr { fun lookup -> Scalar.mul ($1 lookup) ($3 lookup) }
| expr MATMUL expr { fun lookup -> Tensor.matmul ($1 lookup) ($3 lookup) }
;
