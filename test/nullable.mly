%token A B C D EOF
%start <unit> main
%%
main: opt_a many_b opt_c D EOF {}
opt_a: {} | A {}
many_b: {} | B many_b {}
opt_c: {} | C opt_a {}
