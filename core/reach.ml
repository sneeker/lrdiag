type word =
  | Eps
  | Tok of word * int
  | Cat of word * word
  | Edge of { source : int; nt : int; first : int; follow : int; len : int; inner : word }

type fact = { node : int; a : int; z : int; len : int; word : word }

let ez = function Edge e -> e.follow | _ -> -1

let elen = function Edge e -> e.len | _ -> 0

type witness = { state : int; prefix : int array; lookahead : int; word : word; rivals : int array list }

type result = {
  witnesses : witness list;
  pairs : (int * int * int) list;
  facts : int;
  edges : int;
  nodes : int;
  settled : (int * int * int * int * int) array;
}

module Tbl = Hashtbl.Make (struct
  type t = int

  let equal (a : int) b = a = b
  let hash (a : int) = a land max_int
end)

let wide = Sys.int_size > 32

let multiplier = if wide then (0x1E3779B9 lsl 32) lor 0x7F4A7C15 else 0

module Map = struct
  type t = { mutable keys : int array; mutable vals : int array; mutable size : int }

  let create n =
    let cap = ref 1024 in
    while !cap < 2 * n do cap := 2 * !cap done;
    { keys = Array.make !cap (-1); vals = Array.make !cap 0; size = 0 }

  let slot keys k =
    let mask = Array.length keys - 1 in
    let rec go i = let k' = Array.unsafe_get keys i in if k' = k || k' = -1 then i else go ((i + 1) land mask) in
    if wide then go ((k * multiplier) lsr 17 land mask)
    else
      let h = k * 0x2545F491 in
      go ((h lxor (h lsr 15)) land mask)

  let find m k = let i = slot m.keys k in if m.keys.(i) = k then m.vals.(i) else min_int

  let rec set m k v =
    let i = slot m.keys k in
    if m.keys.(i) = k then m.vals.(i) <- v
    else if 2 * (m.size + 1) > Array.length m.keys then begin
      let keys = m.keys and vals = m.vals in
      m.keys <- Array.make (2 * Array.length keys) (-1);
      m.vals <- Array.make (2 * Array.length keys) 0;
      m.size <- 0;
      Array.iteri (fun j k' -> if k' >= 0 then set m k' vals.(j)) keys;
      set m k v
    end
    else begin
      m.keys.(i) <- k;
      m.vals.(i) <- v;
      m.size <- m.size + 1
    end
end

let rec fill buf pos = function
  | Eps -> pos
  | Tok (w, t) ->
      let pos = fill buf pos w in
      buf.(pos) <- t;
      pos + 1
  | Cat (u, v) -> fill buf (fill buf pos u) v
  | Edge e -> fill buf pos e.inner

let materialise len w =
  let buf = Array.make len 0 in
  ignore (fill buf 0 w);
  buf

let encoder (rank : int array) len =
  let buf = Array.make (max len 1) 0 in
  fun w ->
    ignore (fill buf 0 w);
    let b = Bytes.create (2 * len) in
    for i = 0 to len - 1 do
      let r = rank.(buf.(i)) in
      Bytes.unsafe_set b (2 * i) (Char.unsafe_chr (r lsr 8));
      Bytes.unsafe_set b ((2 * i) + 1) (Char.unsafe_chr (r land 255))
    done;
    Bytes.unsafe_to_string b

let order rank len key word xs =
  if len = 0 then xs
  else begin
    let encode = encoder rank len in
    let best = Tbl.create 1024 in
    List.iter
      (fun x ->
        let k = key x and s = encode (word x) in
        match Tbl.find_opt best k with
        | Some (s', _) when String.compare s' s <= 0 -> ()
        | _ -> Tbl.replace best k (s, x))
      xs;
    let arr = Array.of_seq (Tbl.to_seq_values best) in
    Array.sort (fun (s, _) (s', _) -> String.compare s s') arr;
    Array.fold_right (fun (_, x) acc -> x :: acc) arr []
  end

let assoc (keys : int array) (vals : int array) k =
  let rec go i = if i = Array.length keys then -1 else if keys.(i) = k then vals.(i) else go (i + 1) in
  go 0

module Queue = struct
  type 'a t = { mutable buckets : 'a list array; mutable now : 'a list; mutable level : int }

  let create () = { buckets = Array.make 16 []; now = []; level = 0 }

  let push q len x =
    if len = q.level then q.now <- x :: q.now
    else begin
      if len >= Array.length q.buckets then begin
        let b = Array.make ((2 * len) + 1) [] in
        Array.blit q.buckets 0 b 0 (Array.length q.buckets);
        q.buckets <- b
      end;
      q.buckets.(len) <- x :: q.buckets.(len)
    end

  let drain q sort process =
    let rec now () =
      match q.now with
      | [] -> ()
      | x :: rest ->
          q.now <- rest;
          process x;
          now ()
    in
    let rec level l =
      if l < Array.length q.buckets then begin
        q.level <- l;
        let xs = sort l q.buckets.(l) in
        q.buckets.(l) <- [];
        now ();
        List.iter
          (fun x ->
            process x;
            now ())
          xs;
        level (l + 1)
      end
    in
    level 0
end

type trie = {
  state : int array;
  source : int array;
  tkeys : int array array;
  tnodes : int array array;
  nkeys : int array array;
  nnodes : int array array;
  prods : int array array;
  roots : int array;
}

let trie (g : Grammar.t) =
  let nn = Array.length g.nonterminals in
  let productions = Array.make nn [] in
  for p = Array.length g.lhs - 1 downto 0 do
    if not g.start.(p) then productions.(g.lhs.(p)) <- p :: productions.(g.lhs.(p))
  done;
  let state = ref [] and source = ref [] and children = ref [] and prods = ref [] in
  let count = ref 0 in
  let nodes = Hashtbl.create 4096 in
  let fresh st src =
    let n = !count in
    incr count;
    state := st :: !state;
    source := src :: !source;
    n
  in
  let target st = function Grammar.T t -> g.shift.(st).(t) | Grammar.N n -> Grammar.goto g st n in
  let child n st x =
    match Hashtbl.find_opt nodes (n, x) with
    | Some c -> c
    | None ->
        let c = fresh (target st x) (-1) in
        Hashtbl.replace nodes (n, x) c;
        children := (n, x, c) :: !children;
        c
  in
  let roots =
    Array.init g.states (fun s ->
        let root = fresh s s in
        List.iter
          (fun (a, _) ->
            List.iter
              (fun p ->
                let rhs = g.rhs.(p) in
                let rec walk n st i =
                  if i = Array.length rhs then prods := (n, p) :: !prods
                  else
                    let st' = target st rhs.(i) in
                    if st' >= 0 then walk (child n st rhs.(i)) st' (i + 1)
                in
                walk root s 0)
              productions.(a))
          g.goto.(s);
        root)
  in
  let n = !count in
  let state = Array.of_list (List.rev !state) in
  let source = Array.of_list (List.rev !source) in
  let parent = Array.make n (-1) in
  List.iter (fun (p, _, c) -> parent.(c) <- p) !children;
  for i = 0 to n - 1 do
    if source.(i) < 0 then begin
      let rec up j = if source.(j) >= 0 then source.(j) else up parent.(j) in
      source.(i) <- up i
    end
  done;
  let tl = Array.make n [] and nl = Array.make n [] and pl = Array.make n [] in
  List.iter
    (fun (p, x, c) -> match x with Grammar.T t -> tl.(p) <- (t, c) :: tl.(p) | Grammar.N a -> nl.(p) <- (a, c) :: nl.(p))
    !children;
  List.iter (fun (n, p) -> pl.(n) <- p :: pl.(n)) !prods;
  let keys l = Array.of_list (List.map fst l) and vals l = Array.of_list (List.map snd l) in
  {
    state;
    source;
    tkeys = Array.map keys tl;
    tnodes = Array.map vals tl;
    nkeys = Array.map keys nl;
    nnodes = Array.map vals nl;
    prods = Array.map Array.of_list pl;
    roots;
  }

let analyse (g : Grammar.t) entry =
  let nt = Array.length g.terminals and nn = Array.length g.nonterminals in
  let tr = trie g in
  let nodes = Array.length tr.state in
  let real = g.real in
  let viable =
    Array.init g.states (fun st ->
        if g.default.(st) >= 0 then real
        else Array.of_list (List.filter (fun z -> not (Grammar.error g st z)) (Array.to_list real)))
  in
  let reduces st z p = g.default.(st) = p || (g.default.(st) < 0 && g.reduce.(st).(z) = p) in
  let best = Map.create 65536 in
  let at : fact list Tbl.t = Tbl.create 4096 in
  let from : word list Tbl.t = Tbl.create 4096 in
  let seen = Map.create 4096 in
  let key n a z = (((n * nt) + a) * nt) + z in
  let q = Queue.create () in
  let push f =
    let k = key f.node f.a f.z in
    let l = Map.find best k in
    if l = min_int || l > f.len then begin
      Map.set best k f.len;
      Queue.push q f.len f
    end
    else if l = f.len then Queue.push q f.len f
  in
  let compose (f : fact) child e =
    push { node = child; a = f.a; z = ez e; len = f.len + elen e; word = Cat (f.word, e) }
  in
  let edges = ref 0 and facts = ref 0 in
  let process f =
    let k = key f.node f.a f.z in
    if Map.find best k >= 0 then begin
      Map.set best k (-1);
      incr facts;
      let n = f.node in
      let st = tr.state.(n) in
      let nkeys = tr.nkeys.(n) in
      if Array.length nkeys > 0 then begin
        let i = (st * nt) + f.z in
        Tbl.replace at i (f :: Option.value ~default:[] (Tbl.find_opt at i));
        Array.iteri
          (fun j a ->
            match Tbl.find_opt from ((((st * nn) + a) * nt) + f.z) with
            | Some es -> List.iter (compose f tr.nnodes.(n).(j)) es
            | None -> ())
          nkeys
      end;
      let c = assoc tr.tkeys.(n) tr.tnodes.(n) f.z in
      if c >= 0 then begin
        let w = Tok (f.word, f.z) and len = f.len + 1 in
        Array.iter (fun z' -> push { node = c; a = f.a; z = z'; len; word = w }) viable.(tr.state.(c))
      end;
      Array.iter
        (fun p ->
          if reduces st f.z p then begin
            let s = tr.source.(n) and a = g.lhs.(p) in
            let ek = (((((s * nn) + a) * nt) + f.a) * nt) + f.z in
            if Map.find seen ek = min_int then begin
              Map.set seen ek 0;
              incr edges;
              let e = Edge { source = s; nt = a; first = f.a; follow = f.z; len = f.len; inner = f.word } in
              let fk = (((s * nn) + a) * nt) + f.a in
              Tbl.replace from fk (e :: Option.value ~default:[] (Tbl.find_opt from fk));
              match Tbl.find_opt at ((s * nt) + f.a) with
              | Some fs ->
                  List.iter
                    (fun (h : fact) ->
                      let c = assoc tr.nkeys.(h.node) tr.nnodes.(h.node) a in
                      if c >= 0 then compose h c e)
                    fs
              | None -> ()
            end
          end)
        tr.prods.(n)
    end
  in
  Array.iteri (fun s root -> Array.iter (fun z -> push { node = root; a = z; z; len = 0; word = Eps }) viable.(s)) tr.roots;
  Queue.drain q (fun len xs -> order g.rank len (fun f -> key f.node f.a f.z) (fun f -> f.word) xs) process;
  let best = Map.create 4096 in
  let errors = ref [] in
  let q = Queue.create () in
  let vpush ((s, z, len, _, _, _) as x) =
    let k = (s * nt) + z in
    let l = Map.find best k in
    if l = min_int || l > len then begin
      Map.set best k len;
      Queue.push q len x
    end
    else if l = len then Queue.push q len x
  in
  let trail = ref [] in
  let visit (s, z, len, w, parent, via) =
    let k = (s * nt) + z in
    if Map.find best k >= 0 then begin
      Map.set best k (-1);
      trail := (s, z, len, parent, via) :: !trail;
      if Grammar.error g s z then errors := (s, z, len, w) :: !errors
      else begin
        let s' = g.shift.(s).(z) in
        if s' >= 0 then Array.iter (fun z' -> vpush (s', z', len + 1, Tok (w, z), s, z)) real;
        List.iter
          (fun (a, s') ->
            match Tbl.find_opt from ((((s * nn) + a) * nt) + z) with
            | Some es -> List.iter (fun e -> vpush (s', ez e, len + elen e, Cat (w, e), s, -1 - a)) es
            | None -> ())
          g.goto.(s)
      end
    end
  in
  Array.iter (fun z -> vpush (entry, z, 0, Eps, -1, 0)) real;
  Queue.drain q (fun len xs -> order g.rank len (fun (s, z, _, _, _, _) -> (s * nt) + z) (fun (_, _, _, w, _, _) -> w) xs) visit;
  let errors = List.rev !errors in
  let pairs = List.map (fun (s, z, len, _) -> (s, z, len)) errors in
  let ranked a = Array.map (fun t -> g.rank.(t)) a in
  let chosen = Hashtbl.create 64 in
  List.iter
    (fun (s, z, len, w) ->
      let full = Array.append (materialise len w) [| z |] in
      let cands = Option.value ~default:[] (Hashtbl.find_opt chosen s) in
      match cands with
      | (prev, _) :: _ when Array.length prev < Array.length full -> ()
      | (prev, _) :: _ when Array.length prev = Array.length full -> Hashtbl.replace chosen s ((full, w) :: cands)
      | _ -> Hashtbl.replace chosen s [ (full, w) ])
    errors;
  let witnesses =
    Hashtbl.fold
      (fun s cands acc ->
        let cands = List.sort (fun (a, _) (b, _) -> compare (ranked a) (ranked b)) cands in
        let full, w = List.hd cands in
        let n = Array.length full - 1 in
        { state = s; prefix = Array.sub full 0 n; lookahead = full.(n); word = w; rivals = List.map fst (List.tl cands) }
        :: acc)
      chosen []
  in
  let key w = (Array.length w.prefix, ranked (Array.append w.prefix [| w.lookahead |])) in
  let witnesses = List.sort (fun x y -> compare (key x) (key y)) witnesses in
  { witnesses; pairs; facts = !facts; edges = !edges; nodes; settled = Array.of_list (List.rev !trail) }
