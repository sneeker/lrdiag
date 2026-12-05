let names (g : Grammar.t) a = List.map (fun t -> `String g.terminals.(t)) (Array.to_list a)

let dot source = `Assoc [ ("dot", `String source) ]

let production (g : Grammar.t) p =
  let rhs = Array.to_list (Array.map (Grammar.symbol g) g.rhs.(p)) in
  String.concat " " ((g.nonterminals.(g.lhs.(p)) :: "->" :: rhs) @ if rhs = [] then [ "ε" ] else [])

let derivation g ~entry (w : Reach.witness) =
  match Derive.build g (Grammar.entry g entry) w with
  | exception Derive.Inconsistent msg -> (`Null, [], Some msg)
  | d ->
      let source, order = Graph.derivation g ~entry d in
      let steps =
        List.map
          (fun (id, prod, src, nt, nodes) ->
            `Assoc
              [
                ("id", `String id);
                ("production", `String (production g prod));
                ("source", `Int src);
                ("target", `Int (Grammar.goto g src nt));
                ("star", `String (Printf.sprintf "%d:%d:%d" src nt prod));
                ("nodes", `List (List.map (fun n -> `String n) nodes));
              ])
          order
      in
      let stars = List.sort_uniq compare (List.map (fun (_, prod, src, nt, _) -> (src, nt, prod)) order) in
      (`Assoc [ ("graph", dot source); ("steps", `List steps) ], stars, None)

let case g ~entry ?(diagnostic = "") ~id ~group (w : Reach.witness) =
  let start = Grammar.entry g entry in
  let r = Replay.run g start (Array.append w.prefix [| w.lookahead |]) in
  let derivation, stars, problem = derivation g ~entry w in
  let _, rep = Graph.hidden r in
  ( `Assoc
      [
        ("id", `String id);
        ("group", `String group);
        ("state", `Int w.state);
        ("tokens", `List (names g (Array.append w.prefix [| w.lookahead |])));
        ("rivals", `List (List.map (fun a -> `List (names g a)) w.rivals));
        ("diagnostic", `String diagnostic);
        ("events", Events.replay g ~entry r);
        ("replay", dot (Graph.render ~standalone:false g ~entry r));
        ("folded", if Graph.runs r = [] then `Null else dot (Graph.render ~fold:true ~standalone:false g ~entry r));
        ("rep", `Assoc (Hashtbl.fold (fun k v acc -> (string_of_int k, `Int v) :: acc) rep []));
        ("runs", `List (List.map (fun (a, b) -> `List [ `Int a; `Int b ]) (Graph.runs r)));
        ("derivation", derivation);
        ("problem", match problem with Some m -> `String m | None -> `Null);
      ],
    stars )

let frontier (g : Grammar.t) (a : Reach.result) =
  let dist = Array.make g.states (-1) and order = Array.make g.states (-1) in
  Array.iteri
    (fun i (s, _, len, _, _) ->
      if order.(s) < 0 then order.(s) <- i;
      if dist.(s) < 0 || len < dist.(s) then dist.(s) <- len)
    a.settled;
  let settled = Array.to_list (Array.map (fun (s, z, len, _, _) -> `List [ `Int s; `String g.terminals.(z); `Int len ]) a.settled) in
  `Assoc
    [
      ("distance", `List (Array.to_list (Array.map (fun d -> `Int d) dist)));
      ("first", `List (Array.to_list (Array.map (fun d -> `Int d) order)));
      ("settled", `List settled);
    ]

let items (g : Grammar.t) =
  `List
    (List.init g.states (fun s ->
         `List (List.map (fun it -> `String (Graph.item_text g s it)) g.items.(s))))

let build ?(cases = []) ?limit (g : Grammar.t) ~entry (a : Reach.result) =
  let all =
    if cases <> [] then cases
    else List.map (fun (w : Reach.witness) -> (w, Printf.sprintf "state %d" w.state, "uncovered", "")) a.witnesses
  in
  let stars = Hashtbl.create 32 in
  let jcases =
    List.map
      (fun ((w : Reach.witness), id, group, diagnostic) ->
        let j, ss = case g ~entry ~diagnostic ~id ~group w in
        List.iter (fun k -> Hashtbl.replace stars k ()) ss;
        j)
      all
  in
  let errors = List.map (fun (w : Reach.witness) -> w.state) a.witnesses in
  let jstars =
    Hashtbl.fold
      (fun (source, nt, prod) () acc -> (Printf.sprintf "%d:%d:%d" source nt prod, dot (Graph.star g ~source ~nt ~prod)) :: acc)
      stars []
  in
  `Assoc
    [
      ("entry", `String entry);
      ("states", `Int g.states);
      ("digits", `Int (Graph.digits g));
      ("automaton", match Graph.search_tree ?limit g ~errors ~settled:a.settled with Some s -> dot s | None -> `Null);
      ("errors", `List (List.map (fun s -> `Int s) errors));
      ("frontier", frontier g a);
      ("items", items g);
      ("stars", `Assoc (List.sort compare jstars));
      ("cases", `List jcases);
    ]

let rec graphs f = function
  | `Assoc [ ("dot", `String s) ] -> `Assoc [ ("dot", `String s); ("svg", f s) ]
  | `Assoc kvs -> `Assoc (List.map (fun (k, v) -> (k, graphs f v)) kvs)
  | `List l -> `List (List.map (graphs f) l)
  | j -> j

let compile ?(file = "grammar.mly") ?start text =
  let g = Lalr.build ~file text in
  let entry = match start with Some s -> s | None -> fst (List.hd g.Grammar.entries) in
  let a = Reach.analyse g (Grammar.entry g entry) in
  match build g ~entry a with
  | `Assoc kvs -> `Assoc (("entries", `List (List.map (fun (n, _) -> `String n) g.Grammar.entries)) :: kvs)
  | j -> j
