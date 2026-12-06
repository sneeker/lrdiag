%token INT PLUS STAR LPAREN RPAREN EOF
%start <unit> main
%%
main: expr EOF {}
expr: expr PLUS term {} | term {}
term: term STAR factor {} | factor {}
factor: INT {} | LPAREN expr RPAREN {}
