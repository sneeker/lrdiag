let cell (g : Grammar.t) (c : Replay.cell) =
  match c.symbol with None -> string_of_int c.state | Some s -> Printf.sprintf "%s:%d" (Grammar.symbol g s) c.state

let stack g st = String.concat " " (List.rev_map (cell g) st)

let tokens (g : Grammar.t) (r : Replay.t) = Array.to_list (Array.map (fun t -> g.terminals.(t)) r.tokens)

let cursor names consumed =
  let before = List.filteri (fun i _ -> i < consumed) names and after = List.filteri (fun i _ -> i >= consumed) names in
  String.concat " " (before @ [ "▮" ] @ after)

let explain oc (g : Grammar.t) ~entry (r : Replay.t) =
  let p fmt = Printf.fprintf oc fmt in
  let names = tokens g r in
  p "entry     %s\n" entry;
  p "tokens    %s\n\n" (if names = [] then "(none)" else String.concat " " names);
  List.iteri
    (fun i (s : Replay.step) ->
      let top = Replay.top s.stack in
      let what =
        match s.action with
        | Replay.Start -> Printf.sprintf "start      in state %d" top.state
        | Replay.Shift { index; terminal; source } ->
            Printf.sprintf "shift      %s (token %d), state %d -> %d" g.terminals.(terminal) index source top.state
        | Replay.Reduce { prod; popped; exposed; default } ->
            Printf.sprintf "reduce     %s%s\n%11spop %d, goto %s from state %d -> %d" (Grammar.production g prod)
              (if default then "  [default]" else "")
              "" (List.length popped) g.nonterminals.(g.lhs.(prod)) exposed.state top.state
        | Replay.Error { index; terminal } ->
            Printf.sprintf "error      state %d has no action on %s (token %d)" top.state g.terminals.(terminal) index
        | Replay.Accept _ -> "accept"
        | Replay.Exhausted -> Printf.sprintf "exhausted  state %d wants another token, none supplied" top.state
      in
      p "%3d  %s\n" i what;
      p "%11sstack  %s\n" "" (stack g s.stack);
      if s.read then Option.iter (fun k -> p "%11sread   %s (token %d)\n" "" (List.nth names k) k) s.pending)
    r.steps;
  p "\n";
  let last = List.nth r.steps (List.length r.steps - 1) in
  match r.outcome with
  | Replay.Rejected { state; index } ->
      p "first error\n";
      p "  consumed   %s\n" (if index = 0 then "(nothing)" else String.concat " " (List.filteri (fun i _ -> i < index) names));
      p "  pending    %s (token %d, not consumed)\n" (List.nth names index) index;
      p "  input      %s\n" (cursor names index);
      p "  state      %d\n" state;
      p "  stack      %s\n" (stack g last.stack);
      List.iter (fun it -> p "  item       %s\n" (Grammar.item g it)) g.items.(state);
      p "  expected   %s\n" (String.concat " " (Grammar.expected g state));
      let rest = List.length names - index - 1 in
      if rest > 0 then p "  ignored    %d supplied token(s) after the error\n" rest
  | Replay.Accepted ->
      p "accepted after consuming %d of %d token(s)\n" last.cursor (List.length names)
  | Replay.Ran_out { state } ->
      p "no error: the supplied tokens ran out in state %d before the parser detected one\n" state;
      p "  consumed   %s\n" (String.concat " " names);
      p "  stack      %s\n" (stack g last.stack);
      p "  this is the end of the supplied sequence, not a declared EOF token\n";
      p "  expected   %s\n" (String.concat " " (Grammar.expected g state))

let check oc ~verbose (t : Check.t) =
  let g = t.grammar in
  let p fmt = Printf.fprintf oc fmt in
  let failing = Check.failing t in
  p "lrdiag check %s: %s --start %s\n" (if Check.ok t then "passed" else "FAILED") t.cmly t.entry;
  p "  %d reachable error states, %d cases, %d failing, %d uncovered\n\n" (List.length t.witnesses)
    (List.length t.verdicts) (List.length failing) (List.length t.uncovered);
  List.iter
    (fun (v : Check.verdict) ->
      p "case %s: %s\n" v.case.id (String.concat ", " (Check.problems v));
      p "  tokens      %s\n" (cursor (v.case.prefix @ [ v.case.lookahead ]) (List.length v.case.prefix));
      p "  replay      %s\n" (Check.explain_status g v);
      if v.shared <> [] then p "  same state  %s\n" (String.concat ", " v.shared);
      (match v.status with
       | Check.Covered s | Check.Early { state = s; _ } ->
           List.iter (fun it -> p "  item        %s\n" (Grammar.item g it)) g.items.(s);
           p "  expected    %s\n" (String.concat " " (Grammar.expected g s))
       | _ -> ());
      if String.trim v.case.diagnostic <> "" then p "  diagnostic  %s\n" v.case.diagnostic;
      p "  reproduce   %s\n\n" (Check.command t.cmly t.entry (v.case.prefix @ [ v.case.lookahead ])))
    failing;
  List.iter
    (fun (w : Reach.witness) ->
      let names = Check.witness_names g w in
      p "uncovered error state %d: shortest reproducer has %d token(s)\n" w.state (List.length names);
      p "  tokens      %s\n" (cursor names (Array.length w.prefix));
      List.iter (fun it -> p "  item        %s\n" (Grammar.item g it)) g.items.(w.state);
      p "  expected    %s\n" (String.concat " " (Grammar.expected g w.state));
      p "  reproduce   %s\n" (Check.command t.cmly t.entry names);
      p "  add case    %s\n\n" (Yojson.Safe.to_string (Suite.case_json (Check.new_case g w))))
    t.uncovered;
  if verbose then
    List.iter
      (fun (v : Check.verdict) ->
        if Check.problems v = [] then begin
          p "case %s: ok\n" v.case.id;
          p "  tokens      %s\n" (cursor (v.case.prefix @ [ v.case.lookahead ]) (List.length v.case.prefix));
          (match v.status with
           | Check.Covered s ->
               List.iter (fun it -> p "  item        %s\n" (Grammar.item g it)) g.items.(s);
               p "  expected    %s\n" (String.concat " " (Grammar.expected g s))
           | _ -> ());
          p "  diagnostic  %s\n\n" v.case.diagnostic
        end)
      t.verdicts

let json (t : Check.t) =
  let g = t.grammar in
  let verdict (v : Check.verdict) =
    let tokens = v.case.prefix @ [ v.case.lookahead ] in
    `Assoc
      ([
         ("id", `String v.case.id);
         ("ok", `Bool (Check.problems v = []));
         ("problems", `List (List.map (fun s -> `String s) (Check.problems v)));
         ("replay", `String (Check.explain_status g v));
         ("tokens", `List (List.map (fun s -> `String s) tokens));
         ("diagnostic", `String v.case.diagnostic);
         ("shared", `List (List.map (fun s -> `String s) v.shared));
         ("command", `String (Check.command t.cmly t.entry tokens));
       ]
      @
      match v.status with
      | Check.Covered s -> [ ("state", `Int s); ("index", `Int (List.length v.case.prefix)) ]
      | Check.Early { state; index } -> [ ("state", `Int state); ("index", `Int index) ]
      | Check.Ran_out s -> [ ("state", `Int s) ]
      | _ -> [])
  in
  let uncovered (w : Reach.witness) =
    let names = Check.witness_names g w in
    `Assoc
      [
        ("state", `Int w.state);
        ("tokens", `List (List.map (fun s -> `String s) names));
        ("length", `Int (List.length names));
        ("expected", `List (List.map (fun s -> `String s) (Grammar.expected g w.state)));
        ("command", `String (Check.command t.cmly t.entry names));
        ("case", Suite.case_json (Check.new_case g w));
      ]
  in
  `Assoc
    [
      ("lrdiag", `Int 1);
      ("command", `String "check");
      ("ok", `Bool (Check.ok t));
      ("grammar", `String t.cmly);
      ("entry", `String t.entry);
      ("menhir", `String Grammar.version);
      ("states", `Int g.states);
      ("reachable_error_states", `Int (List.length t.witnesses));
      ("cases", `List (List.map verdict t.verdicts));
      ("uncovered", `List (List.map uncovered t.uncovered));
    ]

let report (t : Check.t) =
  let g = t.grammar in
  let failing = Check.failing t in
  let uncovered =
    List.map
      (fun (w : Reach.witness) ->
        let names = Check.witness_names g w in
        let r = Replay.run g t.start (Array.append w.prefix [| w.lookahead |]) in
        let c = Check.new_case g w in
        {
          Html.id = Printf.sprintf "uncovered: %s" c.id;
          group = "uncovered";
          problems = [ "uncovered" ];
          message =
            Printf.sprintf "no saved case reaches this error state, and this input of %d tokens is a shortest one that does"
              (List.length names);
          designated = Some (Array.length w.prefix);
          diagnostic = None;
          replay = r;
          command = Check.command t.cmly t.entry names;
          snippet = Some (Yojson.Safe.to_string (Suite.case_json c));
        })
      t.uncovered
  in
  let of_verdict group (v : Check.verdict) =
    let tokens = v.case.prefix @ [ v.case.lookahead ] in
    let r =
      match v.replay with Some r -> r | None -> Replay.run g t.start [||]
    in
    {
      Html.id = v.case.id;
      group;
      problems = Check.problems v;
      message = Check.explain_status g v ^ (if v.shared <> [] then "; the same state is reached by " ^ String.concat ", " v.shared else "");
      designated = Some (List.length v.case.prefix);
      diagnostic = Some v.case.diagnostic;
      replay = r;
      command = Check.command t.cmly t.entry tokens;
      snippet = None;
    }
  in
  let cases =
    uncovered
    @ List.map (of_verdict "failing") failing
    @ List.map (of_verdict "covered") (List.filter (fun v -> Check.problems v = []) t.verdicts)
  in
  let summary =
    if Check.ok t then Printf.sprintf "check passed: all %d error states are covered" (List.length t.witnesses)
    else
      Printf.sprintf "check failed: %d uncovered error state%s, %d failing case%s" (List.length t.uncovered)
        (if List.length t.uncovered = 1 then "" else "s")
        (List.length failing)
        (if List.length failing = 1 then "" else "s")
  in
  let plates =
    if not (Dot.available ()) then `Null
    else
      let reached = Hashtbl.create 32 in
      List.iter (fun (w : Reach.witness) -> Hashtbl.replace reached w.state ()) t.uncovered;
      List.iter (fun (v : Check.verdict) -> match v.status with Check.Covered s -> Hashtbl.replace reached s () | _ -> ()) t.verdicts;
      let diag s = List.find_map (fun (v : Check.verdict) -> match v.status with Check.Covered s' when s = s' -> Some v.case.diagnostic | _ -> None) t.verdicts in
      let chosen = List.filter (fun (w : Reach.witness) -> Hashtbl.mem reached w.state) t.witnesses in
      let chosen = List.filteri (fun i _ -> i < 80) chosen in
      let cases =
        List.map
          (fun (w : Reach.witness) ->
            let group, diagnostic = match diag w.state with Some d -> ("covered", d) | None -> ("uncovered", "") in
            (w, Printf.sprintf "state %d" w.state, group, diagnostic))
          chosen
      in
      try Lrcore.Plate.graphs (fun src -> `String (Dot.inline (Dot.svg src))) (Lrcore.Plate.build ~cases g ~entry:t.entry t.analysis)
      with Dot.Missing _ -> `Null
  in
  Html.page ~title:("lrdiag check · " ^ t.entry) ~grammar:t.cmly ~entry:t.entry ~verdict:(`Bool (Check.ok t)) ~summary
    ~graphviz:(Dot.available ()) ~plates
    (List.map (Html.case_json g ~entry:t.entry) cases)
