open Lrdiag

let failures = ref 0

let test name f =
  match f () with
  | () -> Printf.printf "ok    %s\n%!" name
  | exception e ->
      incr failures;
      Printf.printf "FAIL  %s: %s\n%!" name (Printexc.to_string e)

let check cond fmt = Printf.ksprintf (fun msg -> if not cond then failwith msg) fmt

let grammar name = Grammar.read (name ^ ".cmly")

let messages name =
  let lines = In_channel.with_open_text (name ^ ".messages") In_channel.input_lines in
  let current = ref ("", 0) in
  List.filter_map
    (fun l ->
      if String.length l > 0 && l.[0] <> '#' && String.contains l ':' then begin
        let i = String.index l ':' in
        let entry = String.sub l 0 i in
        let rest = String.trim (String.sub l (i + 1) (String.length l - i - 1)) in
        current := (entry, List.length (String.split_on_char ' ' rest |> List.filter (( <> ) "")));
        None
      end
      else
        match Scanf.sscanf_opt l "## Ends in an error in state: %d." Fun.id with
        | Some s -> Some (fst !current, s, snd !current)
        | None -> None)
    lines

let names g a = Array.to_list (Array.map (fun t -> g.Grammar.terminals.(t)) a)

let witness_names g (w : Reach.witness) = names g w.prefix @ [ g.Grammar.terminals.(w.lookahead) ]

let stacks (r : Replay.t) =
  List.filter_map
    (fun (s : Replay.step) ->
      match s.action with
      | Replay.Shift _ | Replay.Reduce _ -> Some (List.rev_map (fun (c : Replay.cell) -> c.state) s.stack)
      | _ -> None)
    r.steps

let agree g start (e : Fixtures.entry) toks =
  let r = Replay.run g start (Replay.tokens g toks) in
  let o = e.run toks in
  let show l = String.concat " " l in
  let same a b = b = [ -1 ] || a = b in
  check (List.length (stacks r) = List.length o.stacks && List.for_all2 same (stacks r) o.stacks) "stacks differ on %s" (show toks);
  (match (r.outcome, o.outcome) with
   | Replay.Rejected { state; index }, Harness.Error (s, i) ->
       check (state = s && index = i) "error differs on %s: lrdiag %d@%d, menhir %d@%d" (show toks) state index s i
   | Replay.Accepted, Harness.Accepted | Replay.Ran_out _, Harness.Ran_out -> ()
   | _ -> failwith ("outcome differs on " ^ show toks));
  r

let analyses = Hashtbl.create 16

let analysis (f : Fixtures.t) entry =
  match Hashtbl.find_opt analyses (f.name, entry) with
  | Some x -> x
  | None ->
      let g = grammar f.name in
      let start = Grammar.entry g entry in
      let x = (g, start, Reach.analyse g start) in
      Hashtbl.replace analyses (f.name, entry) x;
      x

let per_fixture (f : Fixtures.t) =
  test (f.name ^ ": reachable states and shortest lengths match menhir --list-errors") (fun () ->
      let best = Hashtbl.create 64 in
      List.iter
        (fun (entry, _) ->
          let _, _, r = analysis f entry in
          List.iter
            (fun (w : Reach.witness) ->
              let n = Array.length w.prefix + 1 in
              match Hashtbl.find_opt best w.state with
              | Some m when m <= n -> ()
              | _ -> Hashtbl.replace best w.state n)
            r.witnesses)
        f.entries;
      let ours = List.sort compare (Hashtbl.fold (fun s n acc -> (s, n) :: acc) best []) in
      let theirs = List.sort compare (List.map (fun (_, s, n) -> (s, n)) (messages f.name)) in
      check (List.length ours = List.length theirs) "%d states here, %d in menhir" (List.length ours) (List.length theirs);
      List.iter2
        (fun (s, n) (s', n') -> check (s = s' && n = n') "state %d length %d here, state %d length %d in menhir" s n s' n')
        ours theirs);
  List.iter
    (fun (entry, (e : Fixtures.entry)) ->
      let label = f.name ^ "/" ^ entry in
      test (label ^ ": every witness replays to its error state in the generated parser") (fun () ->
          let g, start, r = analysis f entry in
          List.iter
            (fun (w : Reach.witness) ->
              let toks = witness_names g w in
              let o = e.run toks in
              check (o.outcome = Harness.Error (w.state, Array.length w.prefix)) "witness %s" (String.concat " " toks);
              ignore (agree g start e toks))
            r.witnesses);
      test (label ^ ": lrdiag replay agrees with the generated parser step by step on random input") (fun () ->
          let g, start, _ = analysis f entry in
          let alphabet = Array.of_list (names g g.real) in
          let rng = Random.State.make [| 7 |] in
          for _ = 1 to 400 do
            let n = Random.State.int rng 9 in
            let toks = List.init n (fun _ -> alphabet.(Random.State.int rng (Array.length alphabet))) in
            ignore (agree g start e toks)
          done);
      test (Printf.sprintf "%s: exhaustive enumeration to length %d confirms minimality and the tie-break" label f.depth) (fun () ->
          let g, _, r = analysis f entry in
          let alphabet = List.sort compare (names g g.real) in
          let found = Hashtbl.create 64 in
          e.explore alphabet f.depth (fun s seq ->
              match Hashtbl.find_opt found s with
              | Some prev when List.length prev < List.length seq || (List.length prev = List.length seq && compare prev seq <= 0) -> ()
              | _ -> Hashtbl.replace found s seq);
          List.iter
            (fun (w : Reach.witness) ->
              let toks = witness_names g w in
              if List.length toks <= f.depth then
                match Hashtbl.find_opt found w.state with
                | None -> failwith (Printf.sprintf "state %d not found by enumeration" w.state)
                | Some seq ->
                    check (seq = toks) "state %d: lrdiag chose %s, the lexicographically least shortest is %s" w.state
                      (String.concat " " toks) (String.concat " " seq))
            r.witnesses;
          Hashtbl.iter
            (fun s seq ->
              match List.find_opt (fun (w : Reach.witness) -> w.state = s) r.witnesses with
              | None -> failwith (Printf.sprintf "enumeration reaches error state %d via %s, lrdiag missed it" s (String.concat " " seq))
              | Some w -> check (List.length (witness_names g w) = List.length seq) "length for state %d" s)
            found))
    f.entries

let isomorphic (a : Grammar.t) (b : Grammar.t) =
  let tb = Hashtbl.create 32 and nb = Hashtbl.create 32 in
  Array.iteri (fun i t -> Hashtbl.replace tb t i) b.terminals;
  Array.iteri (fun i n -> Hashtbl.replace nb n i) b.nonterminals;
  check (Array.length a.terminals = Array.length b.terminals) "%d terminals here, %d in menhir" (Array.length a.terminals) (Array.length b.terminals);
  let prod g p = if p < 0 then "-" else Grammar.production g p in
  let map = Hashtbl.create 64 and back = Hashtbl.create 64 and q = Queue.create () in
  let pair x y =
    match Hashtbl.find_opt map x with
    | Some y' -> check (y = y') "state %d maps to both %d and %d" x y y'
    | None ->
        check (not (Hashtbl.mem back y)) "menhir state %d is the image of two states" y;
        Hashtbl.replace map x y;
        Hashtbl.replace back y x;
        Queue.push (x, y) q
  in
  List.iter (fun (n, ea) -> pair ea (Grammar.entry b n)) a.entries;
  while not (Queue.is_empty q) do
    let x, y = Queue.pop q in
    Array.iteri
      (fun t name ->
        let t' = Hashtbl.find tb name in
        let sa = a.shift.(x).(t) and sb = b.shift.(y).(t') in
        check ((sa < 0) = (sb < 0)) "state %d: shift on %s differs" x name;
        if sa >= 0 then pair sa sb;
        check (prod a a.reduce.(x).(t) = prod b b.reduce.(y).(t')) "state %d: reduction on %s is %s here, %s in menhir" x name
          (prod a a.reduce.(x).(t)) (prod b b.reduce.(y).(t')))
      a.terminals;
    check (prod a a.default.(x) = prod b b.default.(y)) "state %d: default reduction differs" x;
    check (List.length a.goto.(x) = List.length b.goto.(y)) "state %d: goto count differs" x;
    List.iter
      (fun (n, x') ->
        let y' = Grammar.goto b y (Hashtbl.find nb a.nonterminals.(n)) in
        check (y' >= 0) "state %d: menhir has no goto on %s" x a.nonterminals.(n);
        pair x' y')
      a.goto.(x)
  done;
  check (Hashtbl.length map = a.states && a.states = b.states) "%d of %d states matched, menhir has %d" (Hashtbl.length map) a.states b.states

let derivations (f : Fixtures.t) =
  List.iter
    (fun (entry, _) ->
      let label = f.name ^ "/" ^ entry in
      test (label ^ ": our LALR(1) construction is isomorphic to menhir --lalr") (fun () ->
          let ours = Grammar.read (f.name ^ ".mly") and theirs = Grammar.read (f.name ^ "_lalr.cmly") in
          isomorphic ours theirs;
          let witnesses g = List.map (witness_names g) (Reach.analyse g (Grammar.entry g entry)).witnesses in
          check (witnesses ours = witnesses theirs) "witnesses differ");
      test (label ^ ": derivations rebuild every witness from its edge facts") (fun () ->
          let g, start, r = analysis f entry in
          List.iter
            (fun (w : Reach.witness) ->
              let d = Derive.build g start w in
              check (d.final = w.state && d.length = Array.length w.prefix) "derivation of state %d ends in %d" w.state d.final;
              check (Derive.tokens d = Array.to_list w.prefix) "tokens of the derivation of state %d" w.state;
              let order = Derive.settle_order d in
              let seen = ref [] in
              List.iter
                (fun n ->
                  (match n with
                   | Derive.Step s ->
                       List.iter (fun k -> match k with Derive.Step _ -> check (List.memq k !seen) "a child settles after its parent" | Derive.Leaf _ -> ()) s.kids;
                       check (Grammar.goto g s.source s.nt = s.target) "edge fact %d -%s-> %d is not a goto" s.source g.nonterminals.(s.nt) s.target;
                       check (g.lhs.(s.prod) = s.nt) "production of %s" g.nonterminals.(s.nt);
                       let branches, _ = Derive.star g s.source s.nt in
                       check (List.exists (fun (p, _, ok) -> p = s.prod && ok) branches) "the star of %d has no path for %s" s.source (Grammar.production g s.prod)
                   | Derive.Leaf _ -> ());
                  seen := n :: !seen)
                order)
            r.witnesses);
      test (label ^ ": the second search settles each witness at its length, through real transitions") (fun () ->
          let g, _, r = analysis f entry in
          let best = Hashtbl.create 64 in
          Array.iter (fun (s, z, len, _, _) -> if not (Hashtbl.mem best (s, z)) then Hashtbl.replace best (s, z) len) r.settled;
          List.iter
            (fun (w : Reach.witness) ->
              check (Hashtbl.find_opt best (w.state, w.lookahead) = Some (Array.length w.prefix)) "state %d settled at another distance" w.state;
              List.iter (fun rv -> check (Array.length rv = Array.length w.prefix + 1 && compare (Array.map (fun t -> g.rank.(t)) (Array.append w.prefix [| w.lookahead |])) (Array.map (fun t -> g.rank.(t)) rv) < 0) "rival of state %d is not a later word of equal length" w.state) w.rivals)
            r.witnesses;
          Array.iter
            (fun (s, _, _, p, via) ->
              if p >= 0 then
                if via >= 0 then check (g.shift.(p).(via) = s) "%d does not shift %s to %d" p g.terminals.(via) s
                else check (Grammar.goto g p (-1 - via) = s) "%d has no goto to %d" p s)
            r.settled))
    f.entries

let fixture name = List.find (fun (f : Fixtures.t) -> f.name = name) Fixtures.all

let entry name = snd (List.hd (fixture name).entries)

let replay name toks =
  let g = grammar name in
  let _, start = Grammar.select g None in
  agree g start (entry name) toks

let behaviours () =
  test "nullable: empty fragments reduce with nothing popped" (fun () ->
      let r = replay "nullable" [ "D"; "EOF" ] in
      check (r.outcome = Replay.Accepted) "D EOF accepted";
      let empties =
        List.filter (fun (s : Replay.step) -> match s.action with Replay.Reduce { popped = []; _ } -> true | _ -> false) r.steps
      in
      check (List.length empties >= 3) "expected three empty reductions, saw %d" (List.length empties));
  test "arith: consecutive reductions on one pending token" (fun () ->
      let r = replay "arith" [ "INT"; "RPAREN" ] in
      let rec run best cur = function
        | [] -> max best cur
        | ({ action = Replay.Reduce _; _ } : Replay.step) :: rest -> run best (cur + 1) rest
        | _ :: rest -> run (max best cur) 0 rest
      in
      check (run 0 0 r.steps >= 2) "expected a run of reductions";
      check (match r.outcome with Replay.Rejected { index = 1; _ } -> true | _ -> false) "error on RPAREN");
  test "default reductions are taken without consulting the lookahead" (fun () ->
      let r = replay "arith" [ "INT"; "PLUS" ] in
      check
        (List.exists (fun (s : Replay.step) -> match s.action with Replay.Reduce { default = true; _ } -> true | _ -> false) r.steps)
        "no default reduction seen");
  test "%on_error_reduce moves the error to the state after the reduction" (fun () ->
      let a = replay "onerror" [ "INT"; "INT" ] and b = replay "plain" [ "INT"; "INT" ] in
      let ga = grammar "onerror" and gb = grammar "plain" in
      let items g (r : Replay.t) =
        match r.outcome with
        | Replay.Rejected { state; _ } -> List.map (Grammar.item g) g.items.(state)
        | _ -> failwith "expected an error"
      in
      check (List.mem "stmt -> expr . SEMI" (items ga a)) "onerror error state";
      check (List.mem "expr -> INT ." (items gb b)) "plain error state");
  test "multiple entry points have separate reachable sets" (fun () ->
      let f = fixture "multi" in
      let _, _, a = analysis f "array" and _, _, b = analysis f "item" in
      check (List.length a.witnesses <> List.length b.witnesses || a.witnesses <> b.witnesses) "entries look identical");
  test "eof: the end of supplied tokens is not an EOF token" (fun () ->
      check ((replay "eof" [ "A"; "B" ]).outcome = Replay.Accepted) "A B accepted without asking for more";
      check (match (replay "eof" [ "A" ]).outcome with Replay.Ran_out _ -> true | _ -> false) "A runs out";
      check (match (replay "config" [ "IDENT"; "EQUAL"; "INT"; "SEMI" ]).outcome with Replay.Ran_out _ -> true | _ -> false)
        "config without EOF runs out";
      check ((replay "config" [ "IDENT"; "EQUAL"; "INT"; "SEMI"; "EOF" ]).outcome = Replay.Accepted) "config with EOF accepted";
      check (match (replay "config" [ "IDENT"; "EOF" ]).outcome with Replay.Rejected { index = 1; _ } -> true | _ -> false)
        "EOF as an offending token";
      check (match (replay "config" []).outcome with Replay.Ran_out _ -> true | _ -> false) "no tokens at all");
  test "analysis is deterministic" (fun () ->
      let g = grammar "config" in
      let s = Grammar.entry g "program" in
      check ((Reach.analyse g s).witnesses = (Reach.analyse g s).witnesses) "two runs differ")

let suite = Suite.read "diagnostics.json"

let checks () =
  test "check: the example suite passes on revision 1" (fun () ->
      let t = Check.run ~cmly:"config.cmly" (grammar "config") "program" suite in
      check (Check.ok t) "expected a green check");
  test "check: the include edit leaves exactly one uncovered state, a new case fixes it" (fun () ->
      let g = grammar "include" in
      let t = Check.run ~cmly:"include.cmly" g "program" suite in
      check (not (Check.ok t)) "expected a red check";
      check (Check.failing t = []) "saved cases should still pass";
      match t.uncovered with
      | [ w ] ->
          check (List.mem "item -> INCLUDE . STRING" (List.map (Grammar.item g) g.items.(w.state))) "uncovered state";
          let c = { (Check.new_case g w) with diagnostic = "Expected a file name in quotes after include." } in
          let t = Check.run ~cmly:"include.cmly" g "program" { suite with cases = suite.cases @ [ c ] } in
          check (Check.ok t) "adding the case should make the check pass"
      | l -> failwith (Printf.sprintf "%d uncovered states" (List.length l)));
  test "check: a pure state renumbering keeps the check green" (fun () ->
      let a = Check.run ~cmly:"config.cmly" (grammar "config") "program" suite in
      let b = Check.run ~cmly:"renumbered.cmly" (grammar "renumbered") "program" suite in
      let states (t : Check.t) = List.map (fun (v : Check.verdict) -> v.status) t.verdicts in
      check (states a <> states b) "the fixture should renumber error states";
      check (Check.ok b) "renumbered grammar should pass");
  test "check: each failure kind is reported" (fun () ->
      let c id prefix lookahead diagnostic = { Suite.id; prefix; lookahead; diagnostic } in
      let cases =
        [
          c "succeeds" [ "IDENT"; "EQUAL"; "INT"; "SEMI" ] "EOF" "d";
          c "exhausted" [ "IDENT"; "EQUAL" ] "INT" "d";
          c "early" [ "IDENT"; "IDENT" ] "SEMI" "d";
          c "one" [ "IDENT" ] "COMMA" "d";
          c "two" [ "IDENT" ] "SEMI" "d";
          c "blank" [] "COMMA" " ";
          c "unknown" [ "NOPE" ] "SEMI" "d";
        ]
      in
      let t = Check.run ~cmly:"config.cmly" (grammar "config") "program" { suite with cases } in
      let got = List.map (fun (v : Check.verdict) -> (v.case.id, Check.problems v)) t.verdicts in
      let expect =
        [
          ("succeeds", [ "succeeds" ]);
          ("exhausted", [ "exhausted" ]);
          ("early", [ "early" ]);
          ("one", [ "shared-state" ]);
          ("two", [ "shared-state" ]);
          ("blank", [ "undiagnosed" ]);
          ("unknown", [ "unknown-token" ]);
        ]
      in
      List.iter2
        (fun (id, p) (id', p') -> check (id = id' && p = p') "%s: %s" id (String.concat "," p))
        got expect)

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

let read f = In_channel.with_open_bin f In_channel.input_all

let run fmt = Printf.ksprintf (fun cmd -> Sys.command (cmd ^ " > cli.out 2> cli.err")) fmt

let cli exe =
  let q = Filename.quote in
  test "cli: exit codes for pass, fail, bad input and unsupported grammars" (fun () ->
      check (run "%s check config.cmly --start program diagnostics.json" (q exe) = 0) "pass";
      check (run "%s check include.cmly --start program diagnostics.json" (q exe) = 1) "fail";
      check (run "%s check include.cmly --start program diagnostics.json --json" (q exe) = 1) "fail json";
      let j = Yojson.Safe.from_file "cli.out" in
      check (Yojson.Safe.Util.member "lrdiag" j = `Int 1) "versioned json";
      check (run "%s check include.cmly --start program diagnostics.json --report report.html" (q exe) = 1) "report keeps exit 1";
      check (Sys.file_exists "report.html") "report written";
      check (run "%s check config.cmly --start nope diagnostics.json" (q exe) = 2) "unknown entry";
      check (run "%s check missing.cmly diagnostics.json" (q exe) = 2) "missing file";
      check (run "%s init errtok.cmly" (q exe) = 3) "error token rejected";
      check (contains (read "cli.err") "error token") "rejection names the reason";
      check (run "%s explain config.cmly --tokens IDENT BOGUS" (q exe) = 2) "unknown token");
  test "cli: dot export and reports work without graphviz, svg says why it cannot" (fun () ->
      let nodot = "LRDIAG_DOT=/nonexistent/dot" in
      check (run "%s %s explain config.cmly --tokens IDENT EQUAL RBRACE --dot w.dot" nodot (q exe) = 0) "dot";
      check (contains (read "w.dot") "digraph") "dot written";
      check (run "%s %s explain config.cmly --tokens IDENT EQUAL RBRACE --svg w.svg" nodot (q exe) = 4) "svg needs dot";
      check (run "%s %s check include.cmly diagnostics.json --report r.html" nodot (q exe) = 1) "report without dot";
      check (contains (read "r.html") "Graphviz dot was not available") "report explains the missing graph");
  test "cli: .mly grammars are accepted and match the menhir table they were built from" (fun () ->
      check (run "%s check config.mly --start program diagnostics.json" (q exe) = 0) "check on mly";
      check (run "%s init errtok.mly" (q exe) = 3) "error token rejected in mly";
      check (run "%s explain config.mly --tokens IDENT EQUAL RBRACE" (q exe) = 0) "explain on mly");
  test "cli: figures writes svg, pdf and dot for every witness, and needs graphviz for svg" (fun () ->
      if Lrdiag.Dot.available () then begin
        check (run "%s figures config.mly --out figs" (q exe) = 0) "figures";
        let files = Array.to_list (Sys.readdir "figs") in
        List.iter (fun f -> check (List.mem f files) "%s missing" f) [ "search.svg"; "search.pdf"; "state-16-derivation.pdf"; "state-16-replay.svg" ];
        check (String.sub (read "figs/search.pdf") 0 5 = "%PDF-") "pdf header";
        check (contains (read "figs/state-16-derivation.svg") "Libertinus Serif") "font in svg"
      end;
      check (run "LRDIAG_DOT=/nonexistent/dot %s figures config.mly --out figs2 -f dot" (q exe) = 0) "dot only";
      check (Sys.file_exists "figs2/search.dot") "dot written";
      check (run "LRDIAG_DOT=/nonexistent/dot %s figures config.mly --out figs3" (q exe) = 4) "svg needs dot");
  test "export: quotes, angle brackets and ampersands are escaped per output" (fun () ->
      let d = {|say "hi" <b>bold</b> & 'x' \n|} in
      check (run "%s explain config.cmly --tokens IDENT EQUAL RBRACE --diagnostic %s --dot e.dot --html e.html" (q exe) (q d) = 0) "export";
      let dot = read "e.dot" and html = read "e.html" in
      check (contains dot "say &quot;hi&quot; &lt;b&gt;bold&lt;/b&gt; &amp; &#39;x&#39; \\n") "dot label escaping";
      check (not (contains dot "<b>bold")) "raw markup in dot";
      check (not (contains html "<b>bold")) "raw markup in html";
      let u code = "\\" ^ "u00" ^ code in
      check (contains html (String.concat "" [ {|say \"hi\" |}; u "3c"; "b"; u "3e"; "bold"; u "3c"; "/b"; u "3e"; " "; u "26"; {| 'x' \\n|} ])) "html json escaping";
      if Lrdiag.Dot.available () then begin
        check (run "%s explain config.cmly --tokens IDENT EQUAL RBRACE --diagnostic %s --svg e.svg" (q exe) (q d) = 0) "svg";
        let svg = read "e.svg" in
        check (contains svg "&quot;hi&quot; &lt;b&gt;bold&lt;/b&gt; &amp;") "svg text escaping";
        check (contains html (u "3c" ^ "svg")) "embedded svg"
      end)

let () =
  let exe = Sys.argv.(1) in
  List.iter per_fixture Fixtures.all;
  List.iter derivations (List.filter (fun (f : Fixtures.t) -> f.name <> "errtok") Fixtures.all);
  behaviours ();
  checks ();
  cli exe;
  if !failures > 0 then begin
    Printf.printf "%d test(s) failed\n" !failures;
    exit 1
  end
