%token INT LPAREN RPAREN PLUS SEMI EOF
%start <unit> main
%on_error_reduce expr
%%
main: stmts EOF {}
stmts: {} | stmt stmts {}
stmt: expr SEMI {}
expr: INT {} | INT LPAREN RPAREN {} | expr PLUS INT {}
