%token NUM COMMA LBRACKET RBRACKET EOF
%start <unit> item array
%%
item: value EOF {}
array: LBRACKET values RBRACKET EOF {}
values: {} | value {} | value COMMA values {}
value: NUM {} | LBRACKET values RBRACKET {}
