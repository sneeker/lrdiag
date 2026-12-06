type case = { id : string; prefix : string list; lookahead : string; diagnostic : string }

type t = { entry : string; cases : case list }

let format = 1

exception Malformed of string

let slug s =
  String.map (fun c -> match c with 'A' .. 'Z' -> Char.lowercase_ascii c | 'a' .. 'z' | '0' .. '9' -> c | _ -> '-') s

let ident prefix lookahead =
  String.concat "-" (List.map slug prefix @ [ "at"; slug lookahead ])

let unique ids =
  let used = Hashtbl.create 64 in
  List.map
    (fun id ->
      let rec pick i =
        let c = if i = 1 then id else Printf.sprintf "%s-%d" id i in
        if Hashtbl.mem used c then pick (i + 1) else c
      in
      let c = pick 1 in
      Hashtbl.replace used c ();
      c)
    ids

let case_json c =
  `Assoc
    [
      ("id", `String c.id);
      ("prefix", `List (List.map (fun t -> `String t) c.prefix));
      ("lookahead", `String c.lookahead);
      ("diagnostic", `String c.diagnostic);
    ]

let to_json s =
  `Assoc
    [
      ("lrdiag", `Int format);
      ("entry", `String s.entry);
      ("cases", `List (List.map case_json s.cases));
    ]

let write file s =
  let text = Yojson.Safe.pretty_to_string ~std:true (to_json s) ^ "\n" in
  if file = "-" then print_string text
  else Out_channel.with_open_bin file (fun oc -> Out_channel.output_string oc text)

let read file =
  let json =
    try Yojson.Safe.from_file file with
    | Yojson.Json_error msg -> raise (Malformed (file ^ ": " ^ msg))
    | Sys_error msg -> raise (Malformed msg)
  in
  let fail what = raise (Malformed (Printf.sprintf "%s: %s" file what)) in
  let field name = function `Assoc l -> List.assoc_opt name l | _ -> fail "expected an object" in
  let str name j =
    match field name j with Some (`String s) -> s | _ -> fail ("missing string field " ^ name)
  in
  (match field "lrdiag" json with
   | Some (`Int v) when v = format -> ()
   | Some (`Int v) -> fail (Printf.sprintf "suite format %d, this lrdiag reads format %d" v format)
   | _ -> fail "missing \"lrdiag\" format field");
  let case j =
    let prefix =
      match field "prefix" j with
      | Some (`List l) -> List.map (function `String s -> s | _ -> fail "prefix holds terminal names") l
      | _ -> fail "missing list field prefix"
    in
    { id = str "id" j; prefix; lookahead = str "lookahead" j; diagnostic = str "diagnostic" j }
  in
  let cases = match field "cases" json with Some (`List l) -> List.map case l | _ -> fail "missing list field cases" in
  let ids = Hashtbl.create 64 in
  List.iter
    (fun c ->
      if c.id = "" then fail "a case has an empty id";
      if Hashtbl.mem ids c.id then fail ("duplicate case id " ^ c.id);
      Hashtbl.replace ids c.id ())
    cases;
  { entry = str "entry" json; cases }
