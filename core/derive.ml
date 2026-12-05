exception Inconsistent of string

type node =
  | Leaf of { terminal : int; index : int; source : int; target : int }
  | Step of { nt : int; prod : int; source : int; target : int; first : int; follow : int; kids : node list; low : int; high : int }

type t = { entry : int; spine : node list; lookahead : int; final : int; length : int }

let fail fmt = Printf.ksprintf (fun s -> raise (Inconsistent s)) fmt

let symbol = function Leaf l -> Grammar.T l.terminal | Step s -> Grammar.N s.nt

let production (g : Grammar.t) nt kids =
  let rhs = Array.of_list (List.map symbol kids) in
  let found = ref (-1) in
  Array.iteri (fun p l -> if !found < 0 && l = nt && g.rhs.(p) = rhs && not g.start.(p) then found := p) g.lhs;
  if !found < 0 then fail "no production of %s matches %d symbols" g.nonterminals.(nt) (Array.length rhs);
  !found

let build (g : Grammar.t) entry (w : Reach.witness) =
  let index = ref 0 in
  let rec walk st w acc =
    match w with
    | Reach.Eps -> (st, acc)
    | Reach.Tok (u, t) ->
        let st, acc = walk st u acc in
        let st' = g.shift.(st).(t) in
        if st' < 0 then fail "state %d has no transition on %s" st g.terminals.(t);
        let i = !index in
        incr index;
        (st', Leaf { terminal = t; index = i; source = st; target = st' } :: acc)
    | Reach.Cat (u, v) ->
        let st, acc = walk st u acc in
        walk st v acc
    | Reach.Edge e ->
        if e.source <> st then fail "edge fact rooted at %d used from state %d" e.source st;
        let low = !index in
        let _, kids = walk st e.inner [] in
        let kids = List.rev kids in
        let st' = Grammar.goto g st e.nt in
        if st' < 0 then fail "state %d has no goto on %s" st g.nonterminals.(e.nt);
        let prod = production g e.nt kids in
        (st', Step { nt = e.nt; prod; source = st; target = st'; first = e.first; follow = e.follow; kids; low; high = !index } :: acc)
  in
  let final, spine = walk entry w.word [] in
  if final <> w.state then fail "witness ends in state %d, expected %d" final w.state;
  { entry; spine = List.rev spine; lookahead = w.lookahead; final; length = !index }

let rec leaves = function Leaf l -> [ l.terminal ] | Step s -> List.concat_map leaves s.kids

let tokens d = List.concat_map leaves d.spine

let all d =
  let rec go depth acc = function
    | Leaf _ -> acc
    | Step st as n -> List.fold_left (go (depth + 1)) ((depth, n) :: acc) st.kids
  in
  List.fold_left (go 0) [] d.spine

let size = function Leaf _ -> 1 | Step s -> s.high - s.low

let settle_order d =
  let key (depth, n) = match n with Step s -> (s.high - s.low, s.low, -depth) | Leaf _ -> (0, 0, 0) in
  List.map snd (List.sort (fun a b -> compare (key a) (key b)) (all d))

let star (g : Grammar.t) source nt =
  let edges = Hashtbl.create 16 in
  let branches = ref [] in
  Array.iteri
    (fun p l ->
      if l = nt && not g.start.(p) then begin
        let path = ref [] and st = ref source and ok = ref true in
        Array.iter
          (fun x ->
            if !ok then begin
              let st' = match x with Grammar.T t -> g.shift.(!st).(t) | Grammar.N n -> Grammar.goto g !st n in
              if st' < 0 then ok := false
              else begin
                Hashtbl.replace edges (!st, x, st') ();
                path := (!st, x, st') :: !path;
                st := st'
              end
            end)
          g.rhs.(p);
        branches := (p, List.rev !path, !ok) :: !branches
      end)
    g.lhs;
  (List.rev !branches, Hashtbl.fold (fun k () acc -> k :: acc) edges [] |> List.sort compare)
