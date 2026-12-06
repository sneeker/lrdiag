%token <string> IDENT STRING
%token <int> INT
%token TRUE FALSE INCLUDE
%token LBRACE RBRACE LBRACKET RBRACKET
%token EQUAL SEMI COMMA EOF

%start <Ast.config> program

%%

program:
  | items = list(item) EOF { items }

item:
  | key = IDENT EQUAL v = value SEMI { Ast.Assign (key, v) }
  | name = IDENT LBRACE body = list(item) RBRACE { Ast.Block (name, body) }
  | INCLUDE path = STRING { Ast.Include path }

value:
  | s = STRING { Ast.String s }
  | n = INT { Ast.Int n }
  | TRUE { Ast.Bool true }
  | FALSE { Ast.Bool false }
  | x = IDENT { Ast.Ref x }
  | LBRACKET vs = separated_list(COMMA, value) RBRACKET { Ast.List vs }
