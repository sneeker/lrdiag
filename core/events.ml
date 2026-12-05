let cell (g : Grammar.t) (c : Replay.cell) =
  `Assoc
    [
      ("state", `Int c.state);
      ("symbol", match c.symbol with Some s -> `String (Grammar.symbol g s) | None -> `Null);
      ("visit", `Int c.visit);
      ("first", `Int c.first);
      ("last", `Int c.last);
    ]

let kind = function
  | Replay.Start -> "start"
  | Replay.Shift _ -> "shift"
  | Replay.Reduce _ -> "reduce"
  | Replay.Error _ -> "error"
  | Replay.Accept _ -> "accept"
  | Replay.Exhausted -> "exhausted"

let step (g : Grammar.t) i (s : Replay.step) =
  let top = Replay.top s.stack in
  let extra =
    match s.action with
    | Replay.Start | Replay.Exhausted -> []
    | Replay.Shift { index; terminal; source } ->
        [ ("index", `Int index); ("terminal", `String g.terminals.(terminal)); ("from", `Int source) ]
    | Replay.Reduce { prod; popped; exposed; default } ->
        [
          ("production", `String (Grammar.production g prod));
          ("lhs", `String g.nonterminals.(g.lhs.(prod)));
          ("popped", `List (List.map (cell g) popped));
          ("exposed", cell g exposed);
          ("goto", `Int top.state);
          ("default", `Bool default);
        ]
    | Replay.Error { index; terminal } -> [ ("index", `Int index); ("terminal", `String g.terminals.(terminal)) ]
    | Replay.Accept { prod } -> [ ("production", `String (Grammar.production g prod)) ]
  in
  `Assoc
    ([
       ("step", `Int i);
       ("kind", `String (kind s.action));
       ("state", `Int top.state);
       ("visit", `Int top.visit);
       ("stack", `List (List.rev_map (cell g) s.stack));
       ("cursor", `Int s.cursor);
       ("pending", match s.pending with Some k -> `Int k | None -> `Null);
       ("read", `Bool s.read);
     ]
    @ extra)

let outcome (r : Replay.t) =
  match r.outcome with
  | Replay.Rejected { state; index } ->
      `Assoc [ ("kind", `String "error"); ("state", `Int state); ("index", `Int index) ]
  | Replay.Accepted -> `Assoc [ ("kind", `String "accepted") ]
  | Replay.Ran_out { state } -> `Assoc [ ("kind", `String "exhausted"); ("state", `Int state) ]

let state (g : Grammar.t) s =
  `Assoc
    [
      ("state", `Int s);
      ("items", `List (List.map (fun it -> `String (Grammar.item g it)) g.items.(s)));
      ("expected", `List (List.map (fun t -> `String t) (Grammar.expected g s)));
    ]

let replay (g : Grammar.t) ~entry (r : Replay.t) =
  let last = match r.outcome with Replay.Rejected { state; _ } | Replay.Ran_out { state } -> Some state | Replay.Accepted -> None in
  `Assoc
    [
      ("entry", `String entry);
      ("tokens", `List (Array.to_list (Array.map (fun t -> `String g.terminals.(t)) r.tokens)));
      ("outcome", outcome r);
      ("steps", `List (List.mapi (step g) r.steps));
      ("final", match last with Some s -> state g s | None -> `Null);
    ]
