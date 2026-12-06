%token INT LPAREN RPAREN PLUS SEMI EOF
%start <unit> main
%%
main: stmts EOF {}
stmts: {} | stmt stmts {}
stmt: expr SEMI {}
expr: INT {} | INT LPAREN RPAREN {} | expr PLUS INT {}
