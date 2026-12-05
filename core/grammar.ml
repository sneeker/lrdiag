exception Unsupported of string
exception Invalid of string

type symbol = T of int | N of int

type kind = Regular | Eof | Error | Pseudo

type t = {
  file : string;
  terminals : string array;
  kinds : kind array;
  nonterminals : string array;
  lhs : int array;
  rhs : symbol array array;
  start : bool array;
  states : int;
  shift : int array array;
  reduce : int array array;
  goto : (int * int) list array;
  default : int array;
  sharp : bool array;
  incoming : symbol option array;
  items : (int * int) list array;
  entries : (string * int) list;
  real : int array;
  rank : int array;
}

let make ~file ~terminals ~kinds ~nonterminals ~lhs ~rhs ~start ~shift ~reduce ~goto ~default ~incoming ~items ~entries ~conflicts =
  let ns = Array.length shift in
  let sharp =
    Array.init ns (fun i ->
        default.(i) >= 0
        && Array.exists (fun k -> k = Pseudo) kinds
        &&
        let found = ref false in
        Array.iteri (fun t k -> if k = Pseudo && reduce.(i).(t) = default.(i) then found := true) kinds;
        !found)
  in
  (match conflicts with
   | (s, t) :: _ ->
       raise
         (Unsupported
            (Printf.sprintf
               "state %d keeps a conflict on %s: lrdiag needs a deterministic automaton \
                (menhir without --GLR, every conflict resolved)"
               s t))
   | [] -> ());
  let uses_error = ref None in
  Array.iteri
    (fun p r ->
      Array.iter (function T t when kinds.(t) = Error -> if !uses_error = None then uses_error := Some p | _ -> ()) r)
    rhs;
  (match !uses_error with
   | Some p ->
       raise
         (Unsupported
            (Printf.sprintf
               "production %s uses the error token: recovery through error changes \
                what a syntax error means, so lrdiag rejects it"
               nonterminals.(lhs.(p))))
   | None -> ());
  let entries = List.sort (fun (a, _) (b, _) -> compare a b) entries in
  let nt = Array.length terminals in
  let real = Array.of_list (List.filter (fun t -> kinds.(t) = Regular || kinds.(t) = Eof) (List.init nt Fun.id)) in
  let order = Array.copy real in
  Array.sort (fun a b -> compare terminals.(a) terminals.(b)) order;
  let rank = Array.make nt max_int in
  Array.iteri (fun i t -> rank.(t) <- i) order;
  { file; terminals; kinds; nonterminals; lhs; rhs; start; states = ns; shift; reduce; goto; default; sharp; incoming; items; entries; real; rank }

let entry g name =
  match List.assoc_opt name g.entries with
  | Some s -> s
  | None ->
      raise
        (Invalid
           (Printf.sprintf "%s is not a %%start symbol of %s; entry points: %s" name g.file
              (String.concat ", " (List.map fst g.entries))))

let select g = function
  | Some name -> (name, entry g name)
  | None -> (
      match g.entries with
      | [ (name, s) ] -> (name, s)
      | _ ->
          raise
            (Invalid
               (Printf.sprintf "%s has several entry points, choose one with --start: %s"
                  g.file
                  (String.concat ", " (List.map fst g.entries)))))

let goto g s n = try List.assoc n g.goto.(s) with Not_found -> -1

let error g s t = g.default.(s) < 0 && g.shift.(s).(t) < 0 && g.reduce.(s).(t) < 0

let terminal g name =
  let found = ref (-1) in
  Array.iteri (fun i n -> if n = name then found := i) g.terminals;
  if !found < 0 then
    raise (Invalid (Printf.sprintf "%s is not a terminal of %s" name g.file));
  match g.kinds.(!found) with
  | Regular | Eof -> !found
  | Error | Pseudo ->
      raise (Invalid (Printf.sprintf "%s cannot appear in an input sequence" name))

let symbol g = function T t -> g.terminals.(t) | N n -> g.nonterminals.(n)

let production g p =
  let r = g.rhs.(p) in
  g.nonterminals.(g.lhs.(p))
  ^ " ->"
  ^ (if r = [||] then " ε" else "")
  ^ String.concat "" (Array.to_list (Array.map (fun s -> " " ^ symbol g s) r))

let item g (p, k) =
  let r = g.rhs.(p) in
  let b = Buffer.create 64 in
  Buffer.add_string b (g.nonterminals.(g.lhs.(p)) ^ " ->");
  Array.iteri
    (fun i s ->
      if i = k then Buffer.add_string b " .";
      Buffer.add_string b (" " ^ symbol g s))
    r;
  if k = Array.length r then Buffer.add_string b " .";
  Buffer.contents b

let expected g s =
  if g.default.(s) >= 0 then []
  else
    List.filter (fun t -> g.shift.(s).(t) >= 0 || g.reduce.(s).(t) >= 0) (Array.to_list g.real)
    |> List.map (fun t -> g.terminals.(t))
    |> List.sort compare
