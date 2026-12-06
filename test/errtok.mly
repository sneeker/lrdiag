%token A B EOF
%start <unit> main
%%
main: A B EOF {} | A error EOF {}
