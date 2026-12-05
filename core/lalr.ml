open Mly

let unsupported fmt = Printf.ksprintf (fun s -> raise (Grammar.Unsupported s)) fmt

let rec show = function Name x -> x | App (f, args) -> f ^ "(" ^ String.concat "," (List.map show args) ^ ")"

type prod = { lhs : string; rhs : Grammar.symbol list; prec : string option }

let expand (m : Mly.t) =
  let user = Hashtbl.create 32 in
  List.iter (fun r -> Hashtbl.replace user r.name r) (Lazy.force Mly.library);
  List.iter (fun r -> Hashtbl.replace user r.name r) m.rules;
  let tokens = Hashtbl.create 32 in
  List.iteri (fun i t -> Hashtbl.replace tokens t i) m.tokens;
  if Hashtbl.mem tokens "error" then unsupported "error is reserved for menhir's error token";
  let rec resolve env = function
    | Name x -> (match List.assoc_opt x env with Some a -> a | None -> Name x)
    | App (f, args) ->
        let f = match List.assoc_opt f env with Some (Name g) -> g | Some (App _) -> unsupported "higher-order parameter %s" f | None -> f in
        App (f, List.map (resolve env) args)
  in
  let rule_of line a =
    let f, args = match a with Name x -> (x, []) | App (f, args) -> (f, args) in
    match Hashtbl.find_opt user f with
    | Some r ->
        if List.length r.params <> List.length args then
          unsupported "line %d: %s expects %d argument(s), given %d" line f (List.length r.params) (List.length args);
        (r, List.combine r.params args)
    | None -> unsupported "line %d: %s is neither a token nor a rule" line f
  in
  let nonterminals = ref [] and seen = Hashtbl.create 32 and queue = Queue.create () in
  let rec symbol line a =
    match a with
    | Name x when Hashtbl.mem tokens x -> `T x
    | Name "error" -> `T "error"
    | _ ->
        let r, env = rule_of line a in
        if r.inline then `Inline (r, env)
        else begin
          let key = show a in
          if not (Hashtbl.mem seen key) then begin
            Hashtbl.replace seen key ();
            nonterminals := key :: !nonterminals;
            Queue.push (key, r, env) queue
          end;
          `N key
        end
  and alternatives depth line env (b : branch) =
    if depth > 32 then unsupported "line %d: %%inline expansion does not terminate" line;
    let parts =
      List.map
        (fun a ->
          match symbol line (resolve env a) with
          | `T x -> [ ([ `T x ], None) ]
          | `N x -> [ ([ `N x ], None) ]
          | `Inline (r, env') -> List.concat_map (fun b' -> alternatives (depth + 1) b'.line env' b') r.branches)
        b.producers
    in
    List.fold_right
      (fun choices acc -> List.concat_map (fun (syms, p) -> List.map (fun (rest, q) -> (syms @ rest, match p with Some _ -> p | None -> q)) acc) choices)
      parts [ ([], b.prec) ]
  in
  let prods = ref [] in
  List.iter
    (fun s ->
      match symbol 0 (Name s) with
      | `N _ -> ()
      | _ -> unsupported "%%start symbol %s must be a non-inline rule" s)
    m.starts;
  if m.starts = [] then unsupported "the grammar declares no %%start symbol";
  while not (Queue.is_empty queue) do
    let key, r, env = Queue.pop queue in
    List.iter
      (fun b ->
        List.iter
          (fun (syms, prec) ->
            let rhs = List.map (function `T x -> `T x | `N x -> `N x | `Inline _ -> assert false) syms in
            prods := (key, rhs, prec) :: !prods)
          (alternatives 0 b.line env b))
      r.branches
  done;
  (List.rev !nonterminals, List.rev !prods, tokens)

let build ?(file = "<grammar>") text =
  let m = try Mly.parse text with Mly.Syntax s -> raise (Grammar.Invalid ("syntax error, " ^ s)) in
  let names, raw, _ = expand m in
  let terminals = Array.of_list (m.tokens @ [ "error"; "#" ]) in
  let nt = Array.length terminals in
  let tindex = Hashtbl.create 32 in
  Array.iteri (fun i t -> Hashtbl.replace tindex t i) terminals;
  let kinds = Array.mapi (fun i t -> if i = nt - 1 then Grammar.Pseudo else if t = "error" && i = nt - 2 then Grammar.Error else if t = "EOF" then Grammar.Eof else Grammar.Regular) terminals in
  let nonterminals = Array.of_list (List.map (fun s -> s ^ "'") m.starts @ names) in
  let nn = Array.length nonterminals in
  let nindex = Hashtbl.create 32 in
  Array.iteri (fun i n -> Hashtbl.replace nindex n i) nonterminals;
  let starts = List.length m.starts in
  let sym = function `T x -> Grammar.T (Hashtbl.find tindex x) | `N x -> Grammar.N (Hashtbl.find nindex x) in
  let prods =
    Array.of_list
      (List.mapi (fun i s -> (i, [| Grammar.N (Hashtbl.find nindex s) |], None)) m.starts
      @ List.map (fun (l, r, p) -> (Hashtbl.find nindex l, Array.of_list (List.map sym r), p)) raw)
  in
  let np = Array.length prods in
  let lhs = Array.map (fun (l, _, _) -> l) prods and rhs = Array.map (fun (_, r, _) -> r) prods in
  let start = Array.init np (fun p -> p < starts) in
  let by_lhs = Array.make nn [] in
  for p = np - 1 downto 0 do by_lhs.(lhs.(p)) <- p :: by_lhs.(lhs.(p)) done;
  Array.iteri (fun n ps -> if ps = [] && n >= starts then unsupported "%s has no productions" nonterminals.(n)) by_lhs;
  let nullable = Array.make nn false and first = Array.init nn (fun _ -> Array.make nt false) in
  let changed = ref true in
  while !changed do
    changed := false;
    Array.iteri
      (fun p r ->
        let a = lhs.(p) in
        let rec go i =
          if i = Array.length r then (if not nullable.(a) then (nullable.(a) <- true; changed := true))
          else
            match r.(i) with
            | Grammar.T t -> if not first.(a).(t) then (first.(a).(t) <- true; changed := true)
            | Grammar.N b ->
                Array.iteri (fun t x -> if x && not first.(a).(t) then (first.(a).(t) <- true; changed := true)) first.(b);
                if nullable.(b) then go (i + 1)
        in
        go 0)
      rhs
  done;
  let width = 1 + Array.fold_left (fun m r -> max m (Array.length r)) 0 rhs in
  let item p d = (p * width) + d and prod_of i = i / width and dot_of i = i mod width in
  let after i = let r = rhs.(prod_of i) and d = dot_of i in if d < Array.length r then Some r.(d) else None in
  let closure0 kernel =
    let seen = Hashtbl.create 16 and out = ref [] in
    let rec add i =
      if not (Hashtbl.mem seen i) then begin
        Hashtbl.replace seen i ();
        out := i :: !out;
        match after i with Some (Grammar.N b) -> List.iter (fun p -> add (item p 0)) by_lhs.(b) | _ -> ()
      end
    in
    List.iter add kernel;
    List.rev !out
  in
  let states = Hashtbl.create 64 and kernels = ref [] and count = ref 0 and work = Queue.create () in
  let intern k =
    let k = List.sort_uniq compare k in
    match Hashtbl.find_opt states k with
    | Some s -> s
    | None ->
        let s = !count in
        incr count;
        Hashtbl.replace states k s;
        kernels := k :: !kernels;
        Queue.push (s, k) work;
        s
  in
  let entry_states = List.init starts (fun i -> intern [ item i 0 ]) in
  let trans = Hashtbl.create 256 in
  while not (Queue.is_empty work) do
    let s, k = Queue.pop work in
    let cl = closure0 k in
    let groups = Hashtbl.create 8 and order = ref [] in
    List.iter
      (fun i ->
        match after i with
        | Some x ->
            if not (Hashtbl.mem groups x) then order := x :: !order;
            Hashtbl.replace groups x ((i + 1) :: Option.value ~default:[] (Hashtbl.find_opt groups x))
        | None -> ())
      cl;
    List.iter (fun x -> Hashtbl.replace trans (s, x) (intern (Hashtbl.find groups x))) (List.rev !order)
  done;
  let ns = !count in
  let kernel = Array.make ns [] in
  Hashtbl.iter (fun k s -> kernel.(s) <- k) states;
  let dummy = nt in
  let closure1 seeds =
    let la = Hashtbl.create 16 and work = Queue.create () in
    let add i set =
      let fresh = not (Hashtbl.mem la i) in
      let cur = match Hashtbl.find_opt la i with Some c -> c | None -> let c = Array.make (nt + 1) false in Hashtbl.replace la i c; c in
      let grew = ref false in
      Array.iteri (fun t x -> if x && not cur.(t) then (cur.(t) <- true; grew := true)) set;
      if fresh || !grew then Queue.push i work
    in
    List.iter (fun (i, set) -> add i set) seeds;
    while not (Queue.is_empty work) do
      let i = Queue.pop work in
      let cur = Hashtbl.find la i in
      match after i with
      | Some (Grammar.N b) ->
          let r = rhs.(prod_of i) in
          let look = Array.make (nt + 1) false in
          let rec go d =
            if d = Array.length r then Array.iteri (fun t x -> if x then look.(t) <- true) cur
            else
              match r.(d) with
              | Grammar.T t -> look.(t) <- true
              | Grammar.N c -> Array.iteri (fun t x -> if x then look.(t) <- true) first.(c); if nullable.(c) then go (d + 1)
          in
          go (dot_of i + 1);
          List.iter (fun p -> add (item p 0) look) by_lhs.(b)
      | _ -> ()
    done;
    la
  in
  let la = Array.init ns (fun s -> let h = Hashtbl.create 8 in List.iter (fun i -> Hashtbl.replace h i (Array.make nt false)) kernel.(s); h) in
  let links = Hashtbl.create 256 in
  List.iter (fun s -> List.iter (fun i -> (Hashtbl.find la.(s) i).(nt - 1) <- true) kernel.(s)) entry_states;
  for s = 0 to ns - 1 do
    List.iter
      (fun k ->
        let seed = Array.make (nt + 1) false in
        seed.(dummy) <- true;
        let cl = closure1 [ (k, seed) ] in
        Hashtbl.iter
          (fun i set ->
            match after i with
            | Some x ->
                let s' = Hashtbl.find trans (s, x) in
                let target = Hashtbl.find la.(s') (i + 1) in
                Array.iteri (fun t v -> if v then if t = dummy then Hashtbl.replace links ((s, k), (s', i + 1)) () else target.(t) <- true) set
            | None -> ())
          cl)
      kernel.(s)
  done;
  let changed = ref true in
  while !changed do
    changed := false;
    Hashtbl.iter
      (fun ((s, k), (s', k')) () ->
        let src = Hashtbl.find la.(s) k and dst = Hashtbl.find la.(s') k' in
        Array.iteri (fun t v -> if v && not dst.(t) then (dst.(t) <- true; changed := true)) src)
      links
  done;
  let level = Hashtbl.create 16 in
  List.iteri (fun i (a, ts) -> List.iter (fun t -> Hashtbl.replace level t (i, a)) ts) m.levels;
  let prod_level p =
    match prods.(p) with
    | _, _, Some t -> (match Hashtbl.find_opt level t with Some l -> Some l | None -> unsupported "%%prec %s names a token without precedence" t)
    | _, r, None ->
        Array.fold_left (fun acc x -> match x with Grammar.T t -> (match Hashtbl.find_opt level terminals.(t) with Some l -> Some l | None -> acc) | _ -> acc) None r
  in
  let shift = Array.init ns (fun _ -> Array.make nt (-1)) and reduce = Array.init ns (fun _ -> Array.make nt (-1)) in
  let goto = Array.make ns [] and default = Array.make ns (-1) and incoming = Array.make ns None in
  let items = Array.map (List.map (fun i -> (prod_of i, dot_of i))) kernel in
  let blocked = Array.make ns false in
  Hashtbl.iter
    (fun (s, x) s' ->
      match x with
      | Grammar.T t -> shift.(s).(t) <- s'
      | Grammar.N n -> goto.(s) <- (n, s') :: goto.(s))
    trans;
  Array.iteri (fun s l -> goto.(s) <- List.sort compare l) goto;
  Array.iteri (fun s k -> match k with i :: _ when dot_of i > 0 -> incoming.(s) <- Some rhs.(prod_of i).(dot_of i - 1) | _ -> ()) kernel;
  let problems = ref [] in
  let show_prod p = Grammar.(nonterminals.(lhs.(p)) ^ " ->" ^ String.concat "" (Array.to_list (Array.map (fun x -> " " ^ match x with T t -> terminals.(t) | N n -> nonterminals.(n)) rhs.(p)))) in
  for s = 0 to ns - 1 do
    let seeds = List.map (fun i -> let a = Hashtbl.find la.(s) i in (i, Array.append a [| false |])) kernel.(s) in
    let cl = closure1 seeds in
    Hashtbl.iter
      (fun i set ->
        if after i = None then begin
          let p = prod_of i in
          for t = 0 to nt - 1 do
            if set.(t) then
              if reduce.(s).(t) >= 0 && reduce.(s).(t) <> p then
                problems := Printf.sprintf "state %d: reduce/reduce conflict on %s between %s and %s" s terminals.(t) (show_prod reduce.(s).(t)) (show_prod p) :: !problems
              else if shift.(s).(t) >= 0 then begin
                match (Hashtbl.find_opt level terminals.(t), prod_level p) with
                | Some (lt, _), Some (lp, _) when lt > lp -> ()
                | Some (lt, _), Some (lp, _) when lt < lp -> shift.(s).(t) <- -1; reduce.(s).(t) <- p
                | Some (_, Left), Some _ -> shift.(s).(t) <- -1; reduce.(s).(t) <- p
                | Some (_, Right), Some _ -> ()
                | Some (_, Nonassoc), Some _ -> shift.(s).(t) <- -1; blocked.(s) <- true
                | _ -> problems := Printf.sprintf "state %d: shift/reduce conflict on %s with %s" s terminals.(t) (show_prod p) :: !problems
              end
              else reduce.(s).(t) <- p
          done
        end)
      cl
  done;
  (match List.rev !problems with
   | p :: _ -> unsupported "%s; give the tokens a precedence or rewrite the grammar" p
   | [] -> ());
  let sharp = nt - 1 in
  for s = 0 to ns - 1 do
    if reduce.(s).(sharp) >= 0 then begin
      let other = ref false in
      for t = 0 to nt - 2 do if shift.(s).(t) >= 0 || reduce.(s).(t) >= 0 then other := true done;
      if !other then reduce.(s).(sharp) <- -1
    end
  done;
  for s = 0 to ns - 1 do
    let shifts = Array.exists (fun x -> x >= 0) shift.(s) in
    let ps = List.sort_uniq compare (List.filter (fun p -> p >= 0) (Array.to_list reduce.(s))) in
    match ps with [ p ] when (not shifts) && not blocked.(s) -> default.(s) <- p | _ -> ()
  done;
  let on_error = List.map show m.on_error in
  List.iter (fun n -> if not (Hashtbl.mem nindex n) then unsupported "%%on_error_reduce names %s, which is not a nonterminal of the grammar" n) on_error;
  for s = 0 to ns - 1 do
    begin
      let ps = List.sort_uniq compare (List.filter (fun p -> p >= 0 && List.mem nonterminals.(lhs.(p)) on_error) (Array.to_list reduce.(s))) in
      let rank p = let n = nonterminals.(lhs.(p)) in let rec idx i = function [] -> max_int | x :: r -> if x = n then i else idx (i + 1) r in idx 0 on_error in
      match List.sort (fun a b -> compare (rank a) (rank b)) ps with
      | p :: _ -> for t = 0 to nt - 1 do if kinds.(t) <> Grammar.Error && kinds.(t) <> Grammar.Pseudo && shift.(s).(t) < 0 && reduce.(s).(t) < 0 then reduce.(s).(t) <- p done
      | [] -> ()
    end
  done;
  Grammar.make ~file ~terminals ~kinds ~nonterminals ~lhs ~rhs ~start ~shift ~reduce ~goto ~default ~incoming ~items
    ~entries:(List.mapi (fun i s -> (s, List.nth entry_states i)) m.starts)
    ~conflicts:[]
