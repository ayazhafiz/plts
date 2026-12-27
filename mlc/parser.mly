%{
open Source
%}
%token INPUT LET GRAD WRT RETURN EQ COMMA PLUS MINUS TIMES LPAREN RPAREN EOF
%token <string> NAME
%token <float> NUMBER
%left PLUS MINUS
%left TIMES
%start program
%type <Source.statement list * string list> program
%%
program:
  RETURN names EOF { [], $2 }
| statement program { let stmts, outputs = $2 in $1 :: stmts, outputs }
;
statement:
  INPUT NAME EQ literal { Input ($2, $4) }
| LET names EQ expr {
    match $2 with [name] -> Let (name, $4) | _ -> failwith "expected one name for an expression" }
| LET names EQ GRAD NAME WRT names { Grad ($2, $5, $7) }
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
;
