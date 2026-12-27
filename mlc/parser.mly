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
| INPUT NAME LBRACKET dimensions RBRACKET { Input ($2, Shape $4) }
| LET names EQ expr {
    match $2 with [name] -> Let (name, $4) | _ -> failwith "expected one name for an expression" }
| LET names EQ GRAD NAME WRT names { Grad ($2, $5, $7) }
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
| literal { fun _ -> Scalar.const $1 }
| LPAREN expr RPAREN { $2 }
| expr PLUS expr { fun lookup -> Scalar.add ($1 lookup) ($3 lookup) }
| expr MINUS expr { fun lookup -> Scalar.sub ($1 lookup) ($3 lookup) }
| expr TIMES expr { fun lookup -> Scalar.mul ($1 lookup) ($3 lookup) }
| expr MATMUL expr { fun lookup -> Tensor.matmul ($1 lookup) ($3 lookup) }
;
