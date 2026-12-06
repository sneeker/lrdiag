type entry = {
  run : string list -> Harness.obs;
  explore : string list -> int -> (int -> string list -> unit) -> unit;
}

type t = { name : string; entries : (string * entry) list; depth : int }

let pos = Lexing.dummy_pos

module type S = sig
  module I : MenhirLib.IncrementalEngine.INCREMENTAL_ENGINE

  type a

  val start : Lexing.position -> a I.checkpoint
  val of_name : string -> I.token
end

let make (module S : S) =
  let module H = Harness.Make (S.I) in
  {
    run = (fun names -> H.drive (S.start pos) (Array.of_list (List.map S.of_name names)));
    explore = (fun alphabet depth record -> H.explore (S.start pos) (List.map (fun n -> (n, S.of_name n)) alphabet) depth record);
  }

let arith =
  let open Arith in
  let f = function
    | "INT" -> INT | "PLUS" -> PLUS | "STAR" -> STAR | "LPAREN" -> LPAREN | "RPAREN" -> RPAREN | "EOF" -> EOF
    | n -> failwith n
  in
  { name = "arith"; depth = 7; entries = [ ("main", make (module struct module I = MenhirInterpreter type a = unit let start = Incremental.main let of_name = f end)) ] }

let nullable =
  let open Nullable in
  let f = function "A" -> A | "B" -> B | "C" -> C | "D" -> D | "EOF" -> EOF | n -> failwith n in
  { name = "nullable"; depth = 7; entries = [ ("main", make (module struct module I = MenhirInterpreter type a = unit let start = Incremental.main let of_name = f end)) ] }

let onerror =
  let open Onerror in
  let f = function
    | "INT" -> INT | "LPAREN" -> LPAREN | "RPAREN" -> RPAREN | "PLUS" -> PLUS | "SEMI" -> SEMI | "EOF" -> EOF
    | n -> failwith n
  in
  { name = "onerror"; depth = 7; entries = [ ("main", make (module struct module I = MenhirInterpreter type a = unit let start = Incremental.main let of_name = f end)) ] }

let plain =
  let open Plain in
  let f = function
    | "INT" -> INT | "LPAREN" -> LPAREN | "RPAREN" -> RPAREN | "PLUS" -> PLUS | "SEMI" -> SEMI | "EOF" -> EOF
    | n -> failwith n
  in
  { name = "plain"; depth = 7; entries = [ ("main", make (module struct module I = MenhirInterpreter type a = unit let start = Incremental.main let of_name = f end)) ] }

let multi =
  let open Multi in
  let f = function
    | "NUM" -> NUM | "COMMA" -> COMMA | "LBRACKET" -> LBRACKET | "RBRACKET" -> RBRACKET | "EOF" -> EOF
    | n -> failwith n
  in
  {
    name = "multi";
    depth = 7;
    entries =
      [
        ("array", make (module struct module I = MenhirInterpreter type a = unit let start = Incremental.array let of_name = f end));
        ("item", make (module struct module I = MenhirInterpreter type a = unit let start = Incremental.item let of_name = f end));
      ];
  }

let eof =
  let open Eof in
  let f = function "A" -> A | "B" -> B | n -> failwith n in
  { name = "eof"; depth = 8; entries = [ ("main", make (module struct module I = MenhirInterpreter type a = unit let start = Incremental.main let of_name = f end)) ] }

let config_tokens (type tok) ident string int tt ff lb rb lk rk eq semi comma eof extra : string -> tok = function
  | "IDENT" -> ident | "STRING" -> string | "INT" -> int | "TRUE" -> tt | "FALSE" -> ff
  | "LBRACE" -> lb | "RBRACE" -> rb | "LBRACKET" -> lk | "RBRACKET" -> rk
  | "EQUAL" -> eq | "SEMI" -> semi | "COMMA" -> comma | "EOF" -> eof
  | n -> ( match extra n with Some t -> t | None -> failwith n)

let config =
  let open Config in
  let f = config_tokens (IDENT "x") (STRING "s") (INT 0) TRUE FALSE LBRACE RBRACE LBRACKET RBRACKET EQUAL SEMI COMMA EOF (fun _ -> None) in
  { name = "config"; depth = 6; entries = [ ("program", make (module struct module I = MenhirInterpreter type a = Ast.config let start = Incremental.program let of_name = f end)) ] }

let include_ =
  let open Include in
  let f =
    config_tokens (IDENT "x") (STRING "s") (INT 0) TRUE FALSE LBRACE RBRACE LBRACKET RBRACKET EQUAL SEMI COMMA EOF
      (function "INCLUDE" -> Some INCLUDE | _ -> None)
  in
  { name = "include"; depth = 6; entries = [ ("program", make (module struct module I = MenhirInterpreter type a = Ast.config let start = Incremental.program let of_name = f end)) ] }

let renumbered =
  let open Renumbered in
  let f = config_tokens (IDENT "x") (STRING "s") (INT 0) TRUE FALSE LBRACE RBRACE LBRACKET RBRACKET EQUAL SEMI COMMA EOF (fun _ -> None) in
  { name = "renumbered"; depth = 6; entries = [ ("program", make (module struct module I = MenhirInterpreter type a = Ast.config let start = Incremental.program let of_name = f end)) ] }

let all = [ arith; nullable; onerror; plain; multi; eof; config; include_; renumbered ]
