include Lrcore.Grammar

let version = MenhirSdk.Version.version

let load file =
  let module G = MenhirSdk.Cmly_read.Read (struct let filename = file end) in
  let nt = G.Terminal.count and nn = G.Nonterminal.count in
  let np = G.Production.count and ns = G.Lr1.count in
  let terminals = Array.init nt (fun i -> G.Terminal.name (G.Terminal.of_int i)) in
  let kinds =
    Array.init nt (fun i ->
        match G.Terminal.kind (G.Terminal.of_int i) with
        | `REGULAR -> Regular
        | `EOF -> Eof
        | `ERROR -> Error
        | `PSEUDO -> Pseudo)
  in
  let nonterminals =
    Array.init nn (fun i -> G.Nonterminal.name (G.Nonterminal.of_int i))
  in
  let sym = function
    | G.T t -> T (G.Terminal.to_int t)
    | G.N n -> N (G.Nonterminal.to_int n)
  in
  let lhs = Array.init np (fun i -> G.Nonterminal.to_int (G.Production.lhs (G.Production.of_int i))) in
  let rhs =
    Array.init np (fun i ->
        Array.map (fun (s, _, _) -> sym s) (G.Production.rhs (G.Production.of_int i)))
  in
  let start =
    Array.init np (fun i -> G.Production.kind (G.Production.of_int i) = `START)
  in
  let shift = Array.init ns (fun _ -> Array.make nt (-1)) in
  let reduce = Array.init ns (fun _ -> Array.make nt (-1)) in
  let goto = Array.make ns [] in
  let default = Array.make ns (-1) in
  let incoming = Array.make ns None in
  let items = Array.make ns [] in
  let conflicts = ref [] in
  G.Lr1.iter (fun s ->
      let i = G.Lr1.to_int s in
      List.iter
        (fun (x, s') ->
          let j = G.Lr1.to_int s' in
          match x with
          | G.T t -> shift.(i).(G.Terminal.to_int t) <- j
          | G.N n -> goto.(i) <- (G.Nonterminal.to_int n, j) :: goto.(i))
        (G.Lr1.transitions s);
      goto.(i) <- List.rev goto.(i);
      List.iter
        (fun (t, p) ->
          let t = G.Terminal.to_int t and p = G.Production.to_int p in
          if reduce.(i).(t) >= 0 && reduce.(i).(t) <> p then
            conflicts := (i, terminals.(t)) :: !conflicts;
          if shift.(i).(t) >= 0 then conflicts := (i, terminals.(t)) :: !conflicts;
          reduce.(i).(t) <- p)
        (G.Lr1.get_reductions s);
      (match G.Lr1.default_reduction s with
       | Some p -> default.(i) <- G.Production.to_int p
       | None -> ());
      let core = G.Lr1.lr0 s in
      incoming.(i) <- Option.map sym (G.Lr0.incoming core);
      items.(i) <-
        List.map (fun (p, k) -> (G.Production.to_int p, k)) (G.Lr0.items core));
  make ~file ~terminals ~kinds ~nonterminals ~lhs ~rhs ~start ~shift ~reduce ~goto ~default ~incoming ~items
    ~entries:(List.map (fun (n, _, s) -> (G.Nonterminal.name n, G.Lr1.to_int s)) G.Grammar.entry_points)
    ~conflicts:!conflicts

let read file =
  if not (Sys.file_exists file) then raise (Invalid (file ^ ": no such file"));
  if Filename.check_suffix file ".mly" then
    (try Lrcore.Lalr.build ~file (In_channel.with_open_bin file In_channel.input_all) with Sys_error msg -> raise (Invalid msg))
  else
  try load file with
  | MenhirSdk.Cmly_read.Error msg ->
      raise
        (Unsupported
           (Printf.sprintf "%s: %s (lrdiag reads .cmly files written by menhir %s)" file
              msg version))
  | Sys_error msg -> raise (Invalid msg)

