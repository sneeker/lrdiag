let html s =
  let b = Buffer.create (String.length s + 16) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | '\'' -> Buffer.add_string b "&#39;"
      | '\n' -> Buffer.add_string b "&#10;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let quoted s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let serif = "Libertinus Serif"
let mono = "Libertinus Mono"

type visit = { cell : Replay.cell; parent : int option; born : int; dies : int option }

let visits (r : Replay.t) =
  let table = Hashtbl.create 32 in
  let order = ref [] in
  List.iteri
    (fun i (s : Replay.step) ->
      (match s.action with
       | Replay.Start | Replay.Shift _ | Replay.Reduce _ ->
           let c = Replay.top s.stack in
           if not (Hashtbl.mem table c.visit) then begin
             let parent = match s.stack with _ :: p :: _ -> Some p.Replay.visit | _ -> None in
             Hashtbl.replace table c.visit { cell = c; parent; born = i; dies = None };
             order := c.visit :: !order
           end
       | _ -> ());
      match s.action with
      | Replay.Reduce { popped; _ } ->
          List.iter
            (fun (c : Replay.cell) ->
              match Hashtbl.find_opt table c.visit with
              | Some v -> Hashtbl.replace table c.visit { v with dies = Some i }
              | None -> ())
            popped
      | _ -> ())
    r.steps;
  (table, List.rev !order)

let runs (r : Replay.t) =
  let steps = Array.of_list r.steps in
  let n = Array.length steps in
  let is_reduce i = match steps.(i).action with Replay.Reduce _ -> true | _ -> false in
  let rec go i acc =
    if i >= n then List.rev acc
    else if is_reduce i then begin
      let j = ref i in
      while !j + 1 < n && is_reduce (!j + 1) do incr j done;
      go (!j + 1) (if !j - i + 1 >= 3 then (i, !j) :: acc else acc)
    end
    else go (i + 1) acc
  in
  go 0 []

let hidden (r : Replay.t) =
  let table, _ = visits r in
  let hide = Hashtbl.create 16 in
  let rep = Hashtbl.create 16 in
  let steps = Array.of_list r.steps in
  List.iter
    (fun (a, b) ->
      let survivor = (Replay.top steps.(b).stack).visit in
      Hashtbl.iter
        (fun id v ->
          match v.dies with
          | Some d when v.born >= a && v.born <= b && d >= a && d <= b ->
              Hashtbl.replace hide id ();
              Hashtbl.replace rep id survivor
          | _ -> ())
        table)
    (runs r);
  (hide, rep)

let span (c : Replay.cell) =
  if c.first = c.last then Printf.sprintf "at %d" c.first else Printf.sprintf "tokens %d to %d" c.first c.last

let terminal_label t = html (String.lowercase_ascii t)

let nonterminal_label n = Printf.sprintf "<I>%s</I>" (html n)

let style b ~rankdir =
  Printf.bprintf b "  graph [rankdir=%s, bgcolor=white, nodesep=0.34, ranksep=0.42, pad=0.12, ordering=out, fontname=%s, fontsize=11];\n" rankdir (quoted serif);
  Printf.bprintf b "  node [shape=circle, fixedsize=true, width=0.42, height=0.42, color=\"#111111\", penwidth=0.9, style=filled, fillcolor=white, fontname=%s, fontsize=11];\n" (quoted serif);
  Printf.bprintf b "  edge [color=\"#111111\", penwidth=0.9, arrowhead=normal, arrowsize=0.62, fontname=%s, fontsize=9];\n" (quoted serif)

let digits (g : Grammar.t) = String.length (string_of_int (max 1 (g.states - 1)))

let reduces (g : Grammar.t) s = g.default.(s) >= 0 || Array.exists (fun p -> p >= 0) g.reduce.(s)

let render ?(fold = false) ?(standalone = true) ?diagnostic (g : Grammar.t) ~entry (r : Replay.t) =
  let b = Buffer.create 4096 in
  let add fmt = Printf.bprintf b fmt in
  let table, order = visits r in
  let hide, _ = if fold then hidden r else (Hashtbl.create 1, Hashtbl.create 1) in
  let runs = if fold then runs r else [] in
  add "digraph lrdiag {\n";
  style b ~rankdir:"TB";
  let digits = digits g and reduces = reduces g in
  if standalone then begin
    let tokens = String.concat " " (Array.to_list (Array.map (fun t -> g.terminals.(t)) r.tokens)) in
    let diag =
      match diagnostic with
      | Some d when String.trim d <> "" -> Printf.sprintf "<BR ALIGN=\"LEFT\"/><I>%s</I>" (html d)
      | _ -> ""
    in
    add "  label=<%s: <FONT FACE=%s>%s</FONT>%s>; labelloc=t; labeljust=l;\n" (html entry) (quoted mono) (html tokens) diag
  end;
  List.iter
    (fun id ->
      if not (Hashtbl.mem hide id) then begin
        let v = Hashtbl.find table id in
        add "  v%d [id=\"v%d\", class=\"q%d\", label=\"%0*d\"%s, tooltip=%s];\n" id id v.cell.state digits v.cell.state
          (if reduces v.cell.state then ", peripheries=2" else "")
          (quoted (Printf.sprintf "state %d, %s" v.cell.state (span v.cell)))
      end)
    order;
  let steps = Array.of_list r.steps in
  let in_run i = List.find_opt (fun (a, b) -> i >= a && i <= b) runs in
  Array.iteri
    (fun i (s : Replay.step) ->
      let top = Replay.top s.stack in
      match s.action with
      | Replay.Shift { terminal; _ } ->
          Option.iter
            (fun p ->
              add "  v%d -> v%d [id=\"e%d\", label=<%s>, tooltip=%s];\n" p top.visit i
                (terminal_label g.terminals.(terminal)) (quoted ("shift " ^ g.terminals.(terminal))))
            (Hashtbl.find table top.visit).parent
      | Replay.Reduce { prod; exposed; _ } ->
          if not (Hashtbl.mem hide top.visit) then begin
            let lhs = nonterminal_label g.nonterminals.(g.lhs.(prod)) in
            let label =
              match in_run i with
              | Some (a, b) when b = i -> Printf.sprintf "%s<BR/><FONT POINT-SIZE=\"10\">%d reductions</FONT>" lhs (b - a + 1)
              | _ -> lhs
            in
            add "  v%d -> v%d [id=\"e%d\", label=<%s>, tooltip=%s];\n" exposed.visit top.visit i label
              (quoted ("reduce " ^ Grammar.production g prod))
          end
      | Replay.Error { terminal; _ } ->
          add "  err [id=\"err\", shape=point, width=0.01, height=0.01, color=\"#ffffff00\", fillcolor=\"#ffffff00\", label=\"\"];\n";
          add "  v%d -> err [id=\"e%d\", class=\"error\", arrowhead=tee, arrowsize=0.9, minlen=1, label=<%s>];\n" top.visit i (terminal_label g.terminals.(terminal))
      | Replay.Exhausted ->
          add "  out [id=\"out\", shape=point, width=0.01, height=0.01, color=\"#ffffff00\", fillcolor=\"#ffffff00\", label=\"\"];\n";
          add "  v%d -> out [id=\"e%d\", class=\"exhausted\", arrowhead=tee, arrowsize=0.9, label=<<I>end of input</I>>];\n" top.visit i
      | Replay.Accept _ ->
          add "  acc [id=\"acc\", shape=point, width=0.01, height=0.01, color=\"#ffffff00\", fillcolor=\"#ffffff00\", label=\"\"];\n";
          add "  v%d -> acc [id=\"e%d\", class=\"accept\", arrowhead=none, label=<<I>accept</I>>];\n" top.visit i
      | Replay.Start -> ())
    steps;
  add "}\n";
  Buffer.contents b


let sized label = let n = String.length label in if n <= 3 then 10 else if n <= 6 then 9 else 8

let fits label = String.length label <= 6

let symbol_node b id ?(cls = "") ~italic label =
  let shape = if fits label then "shape=circle" else "shape=ellipse, fixedsize=false, width=0.42, height=0.42, margin=\"0.04,0.02\"" in
  let text = if italic then Printf.sprintf "<<I>%s</I>>" (html label) else Printf.sprintf "<%s>" (html label) in
  Printf.bprintf b "  %s [id=\"%s\"%s, %s, fontsize=%d, label=%s];\n" id id (if cls = "" then "" else Printf.sprintf ", class=\"%s\"" cls) shape (sized label) text

let derivation (g : Grammar.t) ~entry (d : Derive.t) =
  let b = Buffer.create 4096 in
  let add fmt = Printf.bprintf b fmt in
  add "digraph derivation {\n";
  style b ~rankdir:"TB";
  let count = ref 0 in
  let fresh () = let k = !count in incr count; Printf.sprintf "n%d" k in
  let ids = ref [] in
  let id_of n = List.assq n !ids in
  symbol_node b "root" ~cls:"root" ~italic:true entry;
  let edge parent child i extra =
    add "  %s -> %s [id=\"x%s\", label=<<FONT POINT-SIZE=\"7\">&#160;&#160;%d</FONT>>%s];\n" parent child child i extra
  in
  let rec node parent i n =
    let id = fresh () in
    ids := (n, id) :: !ids;
    (match n with
     | Derive.Leaf l -> symbol_node b id ~cls:(Printf.sprintf "leaf t%d" l.index) ~italic:false (String.lowercase_ascii g.terminals.(l.terminal))
     | Derive.Step s ->
         symbol_node b id ~cls:"step" ~italic:true g.nonterminals.(s.nt);
         if s.kids = [] then begin
           let e = fresh () in
           add "  %s [id=\"%s\", class=\"eps\", shape=circle, style=\"filled,dashed\", label=<&#949;>];\n" e e;
           add "  %s -> %s [id=\"x%s\", style=dashed];\n" id e e
         end
         else List.iteri (fun j k -> node id j k) s.kids);
    edge parent id i ""
  in
  List.iteri (fun i n -> node "root" i n) d.spine;
  symbol_node b "look" ~cls:"lookahead" ~italic:false (String.lowercase_ascii g.terminals.(d.lookahead));
  edge "root" "look" (List.length d.spine) ", style=dashed, class=\"look\"";
  add "}\n";
  let rec subtree n =
    let id = id_of n in
    match n with
    | Derive.Leaf _ -> [ id ]
    | Derive.Step s -> id :: List.concat_map subtree s.kids
  in
  let order =
    List.filter_map
      (fun n -> match n with Derive.Step s -> Some (id_of n, s.prod, s.source, s.nt, subtree n) | Derive.Leaf _ -> None)
      (Derive.settle_order d)
  in
  (Buffer.contents b, order)

let state_node b (g : Grammar.t) ?(cls = "") ?(colour = "") s =
  Printf.bprintf b "  q%d [id=\"q%d\", class=\"q%d%s\", label=\"%0*d\"%s%s];\n" s s s (if cls = "" then "" else " " ^ cls) (digits g) s
    (if colour = "" then "" else Printf.sprintf ", color=\"%s\"" colour)
    (if reduces g s then ", peripheries=2, width=0.36, height=0.36" else "")

let short n = if String.length n <= 16 then n else match String.index_opt n '(' with Some i -> String.sub n 0 i ^ "(\u{2026})" | None -> String.sub n 0 15 ^ "\u{2026}"

let symbol_label (g : Grammar.t) = function
  | Grammar.T t -> html (String.lowercase_ascii g.terminals.(t))
  | Grammar.N n -> nonterminal_label (short g.nonterminals.(n))

let star (g : Grammar.t) ~source ~nt ~prod =
  let branches, edges = Derive.star g source nt in
  let b = Buffer.create 2048 in
  let add fmt = Printf.bprintf b fmt in
  add "digraph star {\n";
  style b ~rankdir:"LR";
  let used = Hashtbl.create 8 in
  List.iter (fun (p, path, _) -> if p = prod then List.iter (fun e -> Hashtbl.replace used e ()) path) branches;
  let states = Hashtbl.create 16 in
  List.iter (fun (s, _, s') -> Hashtbl.replace states s (); Hashtbl.replace states s' ()) edges;
  Hashtbl.replace states source ();
  let target = Grammar.goto g source nt in
  if target >= 0 then Hashtbl.replace states target ();
  List.iter
    (fun s -> state_node b g ~cls:(if s = source then "root" else if s = target then "goal" else "") s)
    (List.sort compare (Hashtbl.fold (fun s () acc -> s :: acc) states []));
  List.iteri
    (fun i ((s, x, s') as e) ->
      add "  q%d -> q%d [id=\"y%d\", label=<%s>%s];\n" s s' i (symbol_label g x) (if Hashtbl.mem used e then ", class=\"used\"" else ""))
    edges;
  if target >= 0 then
    add "  q%d -> q%d [id=\"goal\", class=\"goal\", style=dashed, label=<%s>, constraint=false];\n" source target (nonterminal_label g.nonterminals.(nt));
  add "}\n";
  Buffer.contents b

let search_tree ?(limit = 90) (g : Grammar.t) ~errors ~(settled : (int * int * int * int * int) array) =
  let first = Array.make g.states None in
  Array.iter (fun ((st, _, _, _, _) as x) -> if first.(st) = None then first.(st) <- Some x) settled;
  let present = List.filter (fun st -> first.(st) <> None) (List.init g.states Fun.id) in
  let keep = Hashtbl.create 64 in
  if List.length present <= limit then List.iter (fun st -> Hashtbl.replace keep st ()) present
  else begin
    let dist st = match first.(st) with Some (_, _, l, _, _) -> l | None -> max_int in
    let errs = List.sort (fun a b -> compare (dist a, a) (dist b, b)) (List.filter (fun st -> first.(st) <> None) errors) in
    let rec climb st acc = if st < 0 || Hashtbl.mem keep st || List.mem st acc then acc else match first.(st) with Some (_, _, _, p, _) -> climb p (st :: acc) | None -> acc in
    List.iter (fun e -> let path = climb e [] in if Hashtbl.length keep + List.length path <= limit then List.iter (fun st -> Hashtbl.replace keep st ()) path) errs
  end;
  let kids = Hashtbl.create 64 in
  List.iter
    (fun st -> match first.(st) with Some (_, _, _, p, _) when p >= 0 && Hashtbl.mem keep st -> Hashtbl.replace kids p (st :: Option.value ~default:[] (Hashtbl.find_opt kids p)) | _ -> ())
    (List.rev present);
  let roots = List.filter (fun st -> Hashtbl.mem keep st && match first.(st) with Some (_, _, _, p, _) -> p < 0 || not (Hashtbl.mem keep p) | None -> false) present in
  let rec preorder acc st = List.fold_left preorder (st :: acc) (Option.value ~default:[] (Hashtbl.find_opt kids st)) in
  let kept = List.rev (List.fold_left preorder [] roots) in
  if kept = [] then None
  else begin
    let b = Buffer.create 4096 in
    let add fmt = Printf.bprintf b fmt in
    add "digraph search {\n";
    style b ~rankdir:"TB";
    add "  graph [nodesep=0.3, ranksep=0.42, forcelabels=true];\n";
    let levels = Hashtbl.create 16 in
    List.iter (fun st -> match first.(st) with Some (_, _, l, _, _) -> Hashtbl.replace levels l (st :: Option.value ~default:[] (Hashtbl.find_opt levels l)) | None -> ()) kept;
    let ds = List.sort compare (Hashtbl.fold (fun l _ acc -> l :: acc) levels []) in
    List.iter (fun l -> add "  d%d [id=\"d%d\", class=\"dist\", shape=plaintext, fixedsize=false, width=0.3, fontsize=9, fontcolor=\"#8c8c8c\", label=<<I>d</I> = %d>];\n" l l l) ds;
    let rec chain = function x :: (y :: _ as rest) -> add "  d%d -> d%d [style=invis];\n" x y; chain rest | _ -> () in
    chain ds;
    List.iter
      (fun st -> state_node b g ~cls:(if List.mem st errors then "errstate" else "") ~colour:(if List.mem st errors then "#f2706c" else "") st)
      kept;
    List.iter (fun l -> add "  { rank=same; d%d; %s }\n" l (String.concat "; " (List.map (Printf.sprintf "q%d") (List.filter (fun st -> List.mem st (Hashtbl.find levels l)) kept)))) ds;
    List.iter
      (fun st ->
        match first.(st) with
        | Some (_, _, _, p, via) when p >= 0 && Hashtbl.mem keep p ->
            let label = if via >= 0 then symbol_label g (Grammar.T via) else symbol_label g (Grammar.N (-1 - via)) in
            add "  q%d -> q%d [id=\"a%d_%d\", xlabel=<%s>];\n" p st p st label
        | _ -> ())
      kept;
    add "}\n";
    Some (Buffer.contents b)
  end

let item_text (g : Grammar.t) s (p, k) =
  let r = g.rhs.(p) in
  let syms = Array.to_list (Array.map (function Grammar.T t -> String.lowercase_ascii g.terminals.(t) | Grammar.N n -> g.nonterminals.(n)) r) in
  let before = List.filteri (fun i _ -> i < k) syms and after = List.filteri (fun i _ -> i >= k) syms in
  let body = String.concat " " (before @ [ "\u{2022}" ] @ after) in
  let head = g.nonterminals.(g.lhs.(p)) ^ " \u{2192} " ^ body in
  if k = Array.length r then
    let la = List.filter_map (fun t -> if g.reduce.(s).(t) = p then Some (String.lowercase_ascii g.terminals.(t)) else None) (List.init (Array.length g.terminals) Fun.id) in
    let la = if la = [] && g.default.(s) = p then [ "any" ] else la in
    head ^ ",  {" ^ String.concat ", " la ^ "}" ^ if g.default.(s) = p then "  by default" else ""
  else head
