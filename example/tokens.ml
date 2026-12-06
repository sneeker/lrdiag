let of_name : string -> Config.token = function
  | "IDENT" -> Config.IDENT "x"
  | "STRING" -> Config.STRING "s"
  | "INT" -> Config.INT 0
  | "TRUE" -> Config.TRUE
  | "FALSE" -> Config.FALSE
  | "LBRACE" -> Config.LBRACE
  | "RBRACE" -> Config.RBRACE
  | "LBRACKET" -> Config.LBRACKET
  | "RBRACKET" -> Config.RBRACKET
  | "EQUAL" -> Config.EQUAL
  | "SEMI" -> Config.SEMI
  | "COMMA" -> Config.COMMA
  | "EOF" -> Config.EOF
  | name -> failwith ("no token constructor for " ^ name)
