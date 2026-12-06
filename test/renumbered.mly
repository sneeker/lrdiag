%token EOF COMMA SEMI EQUAL
%token RBRACKET LBRACKET RBRACE LBRACE
%token FALSE TRUE
%token <int> INT
%token <string> STRING IDENT

%start <Ast.config> program

%%

atom:
  | LBRACKET vs = separated_list(COMMA, atom) RBRACKET { Ast.List vs }
  | x = IDENT { Ast.Ref x }
  | FALSE { Ast.Bool false }
  | TRUE { Ast.Bool true }
  | n = INT { Ast.Int n }
  | s = STRING { Ast.String s }

stanza:
  | name = IDENT LBRACE body = list(stanza) RBRACE { Ast.Block (name, body) }
  | key = IDENT EQUAL v = atom SEMI { Ast.Assign (key, v) }

program:
  | items = list(stanza) EOF { items }
