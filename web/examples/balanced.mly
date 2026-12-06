%token A B
%start <unit> main
%%
main: A B {} | A main B {}
