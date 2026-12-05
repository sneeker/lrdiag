exception Syntax of string

type actual = Name of string | App of string * actual list

type branch = { producers : actual list; prec : string option; line : int }

type rule = { name : string; params : string list; inline : bool; branches : branch list }

type assoc = Left | Right | Nonassoc

type t = {
  tokens : string list;
  starts : string list;
  levels : (assoc * string list) list;
  on_error : actual list;
  rules : rule list;
}

type tok =
  | Id of string
  | Directive of string
  | Sep
  | Colon
  | Bar
  | Semi
  | LParen
  | RParen
  | Comma
  | Equal
  | Question
  | Star
  | Plus
  | Action
  | Angle of string
  | End

let fail line fmt = Printf.ksprintf (fun s -> raise (Syntax (Printf.sprintf "line %d: %s" line s))) fmt

let lex text =
  let n = String.length text in
  let line = ref 1 in
  let out = ref [] in
  let emit t = out := (t, !line) :: !out in
  let peek i = if i < n then text.[i] else '\000' in
  let rec skip_block i close =
    if i >= n then fail !line "unterminated comment"
    else if String.length close = 2 && text.[i] = close.[0] && peek (i + 1) = close.[1] then i + 2
    else begin
      if text.[i] = '\n' then incr line;
      skip_block (i + 1) close
    end
  in
  let rec skip_string i q =
    if i >= n then fail !line "unterminated string"
    else if text.[i] = '\\' then skip_string (i + 2) q
    else if text.[i] = q then i + 1
    else begin
      if text.[i] = '\n' then incr line;
      skip_string (i + 1) q
    end
  in
  let rec balanced i depth opening closing =
    if i >= n then fail !line "unbalanced %c" opening
    else
      let c = text.[i] in
      if c = '\n' then (incr line; balanced (i + 1) depth opening closing)
      else if c = '"' then balanced (skip_string (i + 1) '"') depth opening closing
      else if c = '(' && peek (i + 1) = '*' then balanced (skip_block (i + 2) "*)") depth opening closing
      else if c = '\'' && peek (i + 1) = '\\' then
        let rec close j = if j >= n then j else if text.[j] = '\'' then j + 1 else close (j + 1) in
        balanced (close (i + 3)) depth opening closing
      else if c = '\'' && peek (i + 2) = '\'' then balanced (i + 3) depth opening closing
      else if c = '-' && peek (i + 1) = '>' && opening = '<' then balanced (i + 2) depth opening closing
      else if c = opening then balanced (i + 1) (depth + 1) opening closing
      else if c = closing then if depth = 1 then i + 1 else balanced (i + 1) (depth - 1) opening closing
      else balanced (i + 1) depth opening closing
  in
  let ident c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '.' -> true | _ -> false in
  let separators = ref 0 in
  let rec go i =
    if i >= n then ()
    else if !separators >= 2 then ()
    else
      let c = text.[i] in
      match c with
      | '\n' -> incr line; go (i + 1)
      | ' ' | '\t' | '\r' -> go (i + 1)
      | '/' when peek (i + 1) = '*' -> go (skip_block (i + 2) "*/")
      | '/' when peek (i + 1) = '/' ->
          let rec eol j = if j >= n || text.[j] = '\n' then j else eol (j + 1) in
          go (eol i)
      | '(' when peek (i + 1) = '*' -> go (skip_block (i + 2) "*)")
      | '%' when peek (i + 1) = '%' -> incr separators; emit Sep; go (i + 2)
      | '%' when peek (i + 1) = '{' -> go (skip_block (i + 2) "%}")
      | '%' ->
          let j = ref (i + 1) in
          while !j < n && ident text.[!j] do incr j done;
          emit (Directive (String.sub text (i + 1) (!j - i - 1)));
          go !j
      | '{' -> let j = balanced i 0 '{' '}' in emit Action; go j
      | '<' ->
          let j = balanced i 0 '<' '>' in
          emit (Angle (String.sub text (i + 1) (j - i - 2)));
          go j
      | ':' -> emit Colon; go (i + 1)
      | '|' -> emit Bar; go (i + 1)
      | ';' -> emit Semi; go (i + 1)
      | '(' -> emit LParen; go (i + 1)
      | ')' -> emit RParen; go (i + 1)
      | ',' -> emit Comma; go (i + 1)
      | '=' -> emit Equal; go (i + 1)
      | '?' -> emit Question; go (i + 1)
      | '*' -> emit Star; go (i + 1)
      | '+' -> emit Plus; go (i + 1)
      | c when ident c ->
          let j = ref i in
          while !j < n && ident text.[!j] do incr j done;
          emit (Id (String.sub text i (!j - i)));
          go !j
      | '[' -> fail !line "anonymous rules [ ... ] are not supported; name the rule"
      | c -> fail !line "unexpected character %C" c
  in
  go 0;
  emit End;
  Array.of_list (List.rev !out)

let parse text =
  let toks = lex text in
  let pos = ref 0 in
  let peek () = fst toks.(!pos) and line () = snd toks.(!pos) in
  let next () = let t = toks.(!pos) in if fst t <> End then incr pos; fst t in
  let expect t what = if next () <> t then fail (line ()) "expected %s" what in
  let tokens = ref [] and starts = ref [] and levels = ref [] and on_error = ref [] in
  let rec actual () =
    let base =
      match next () with
      | Id x ->
          if peek () = LParen then begin
            ignore (next ());
            let rec args acc =
              let a = actual () in
              match next () with
              | Comma -> args (a :: acc)
              | RParen -> List.rev (a :: acc)
              | _ -> fail (line ()) "expected , or ) in the arguments of %s" x
            in
            App (x, args [])
          end
          else Name x
      | _ -> fail (line ()) "expected a symbol"
    in
    let rec post a =
      match peek () with
      | Question -> ignore (next ()); post (App ("option", [ a ]))
      | Star -> ignore (next ()); post (App ("list", [ a ]))
      | Plus -> ignore (next ()); post (App ("nonempty_list", [ a ]))
      | _ -> a
    in
    post base
  in
  let names () =
    let rec go acc = match peek () with Id x -> ignore (next ()); go (x :: acc) | Angle _ -> ignore (next ()); go acc | _ -> List.rev acc in
    go []
  in
  let rec decls () =
    match peek () with
    | Sep -> ignore (next ())
    | Directive d ->
        let l = line () in
        ignore (next ());
        (match d with
         | "token" -> tokens := !tokens @ names ()
         | "start" -> starts := !starts @ names ()
         | "type" | "parameter" -> ignore (names ())
         | "left" -> levels := !levels @ [ (Left, names ()) ]
         | "right" -> levels := !levels @ [ (Right, names ()) ]
         | "nonassoc" -> levels := !levels @ [ (Nonassoc, names ()) ]
         | "on_error_reduce" ->
             let rec go acc = match peek () with Id _ -> go (actual () :: acc) | _ -> List.rev acc in
             on_error := !on_error @ go []
         | d -> fail l "%%%s is not supported" d);
        decls ()
    | End -> fail (line ()) "missing %%%%"
    | _ -> fail (line ()) "expected a declaration"
  in
  decls ();
  let rules = ref [] in
  let rec rule_list () =
    let inline = ref false in
    let rec flags () =
      match peek () with
      | Directive "inline" -> ignore (next ()); inline := true; flags ()
      | Directive "public" -> ignore (next ()); flags ()
      | _ -> ()
    in
    flags ();
    match peek () with
    | End | Sep -> ()
    | Id "let" when (match toks.(!pos + 1) with (Id _, _) -> true | _ -> false) -> fail (line ()) "the new rule syntax (let x := ...) is not supported; use the classic syntax"
    | Id name ->
        ignore (next ());
        let params =
          if peek () = LParen then begin
            ignore (next ());
            let rec go acc =
              match next () with
              | Id x -> (match next () with Comma -> go (x :: acc) | RParen -> List.rev (x :: acc) | _ -> fail (line ()) "expected , or )")
              | _ -> fail (line ()) "expected a parameter name"
            in
            go []
          end
          else []
        in
        expect Colon ":";
        if peek () = Bar then ignore (next ());
        let rec branches acc =
          let l = line () in
          let rec producers ps =
            match peek () with
            | Id _ ->
                let save = !pos in
                (match next () with
                 | Id _ when peek () = Equal -> ignore (next ())
                 | _ -> pos := save);
                producers (actual () :: ps)
            | _ -> List.rev ps
          in
          let ps = producers [] in
          let prec =
            match peek () with
            | Directive "prec" -> (
                ignore (next ());
                match next () with Id x -> Some x | _ -> fail (line ()) "expected a token after %%prec")
            | _ -> None
          in
          (match peek () with
           | Action -> ignore (next ())
           | Angle _ -> ignore (next ())
           | _ -> fail (line ()) "expected a semantic action in a production of %s" name);
          let b = { producers = ps; prec; line = l } in
          match peek () with
          | Bar -> ignore (next ()); branches (b :: acc)
          | Semi -> ignore (next ()); List.rev (b :: acc)
          | _ -> List.rev (b :: acc)
        in
        let bs = branches [] in
        rules := { name; params; inline = !inline; branches = bs } :: !rules;
        rule_list ()
    | _ -> fail (line ()) "expected a rule"
  in
  rule_list ();
  { tokens = !tokens; starts = !starts; levels = !levels; on_error = !on_error; rules = List.rev !rules }

let standard =
  {|%token SEP
%%
%public option(X): {} | X {}
%public %inline ioption(X): {} | X {}
%public boption(X): {} | X {}
%public loption(X): {} | X {}
%public %inline pair(X, Y): X Y {}
%public %inline separated_pair(X, sep, Y): X sep Y {}
%public %inline preceded(opening, X): opening X {}
%public %inline terminated(X, closing): X closing {}
%public %inline delimited(opening, X, closing): opening X closing {}
%public list(X): {} | X list(X) {}
%public nonempty_list(X): X {} | X nonempty_list(X) {}
%public %inline separated_list(separator, X): loption(separated_nonempty_list(separator, X)) {}
%public separated_nonempty_list(separator, X): X {} | X separator separated_nonempty_list(separator, X) {}
|}

let library = lazy (parse standard).rules
