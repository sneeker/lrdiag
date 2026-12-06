type status =
  | Covered of int
  | Succeeds
  | Ran_out of int
  | Early of { state : int; index : int }
  | Unknown of string

type verdict = {
  case : Suite.case;
  status : status;
  replay : Replay.t option;
  shared : string list;
}

type t = {
  grammar : Grammar.t;
  cmly : string;
  entry : string;
  start : int;
  verdicts : verdict list;
  uncovered : Reach.witness list;
  witnesses : Reach.witness list;
  analysis : Reach.result;
  seconds : float;
}

let shell s =
  if s <> "" && String.for_all (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' | '/' | '+' | ':' | '=' | ',' -> true | _ -> false) s
  then s
  else "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'"

let command cmly entry names =
  String.concat " " ([ "lrdiag"; "explain"; shell cmly; "--start"; shell entry; "--tokens" ] @ List.map shell names)

let names (g : Grammar.t) a = Array.to_list (Array.map (fun t -> g.terminals.(t)) a)

let witness_names g (w : Reach.witness) = names g w.prefix @ [ g.terminals.(w.lookahead) ]

let replay_case g start (c : Suite.case) =
  match Replay.tokens g (c.prefix @ [ c.lookahead ]) with
  | exception Grammar.Invalid msg -> (Unknown msg, None)
  | tokens ->
      let r = Replay.run g start tokens in
      let n = List.length c.prefix in
      let status =
        match r.outcome with
        | Replay.Accepted -> Succeeds
        | Replay.Ran_out { state } -> Ran_out state
        | Replay.Rejected { state; index } when index = n -> Covered state
        | Replay.Rejected { state; index } -> Early { state; index }
      in
      (status, Some r)

let run ~cmly (g : Grammar.t) entry (suite : Suite.t) =
  let t0 = Unix.gettimeofday () in
  let start = Grammar.entry g entry in
  let analysis = Reach.analyse g start in
  let first =
    List.map
      (fun c ->
        let status, replay = replay_case g start c in
        (c, status, replay))
      suite.cases
  in
  let by_state = Hashtbl.create 64 in
  List.iter
    (fun ((c : Suite.case), status, _) ->
      match status with Covered s -> Hashtbl.add by_state s c.id | _ -> ())
    first;
  let verdicts =
    List.map
      (fun ((case : Suite.case), status, replay) ->
        let shared =
          match status with
          | Covered s -> List.filter (fun id -> id <> case.id) (List.rev (Hashtbl.find_all by_state s))
          | _ -> []
        in
        { case; status; replay; shared })
      first
  in
  let uncovered = List.filter (fun (w : Reach.witness) -> not (Hashtbl.mem by_state w.state)) analysis.witnesses in
  {
    grammar = g;
    cmly;
    entry;
    start;
    verdicts;
    uncovered;
    witnesses = analysis.witnesses;
    analysis;
    seconds = Unix.gettimeofday () -. t0;
  }

let problems v =
  (match v.status with
   | Covered _ -> []
   | Succeeds -> [ "succeeds" ]
   | Ran_out _ -> [ "exhausted" ]
   | Early _ -> [ "early" ]
   | Unknown _ -> [ "unknown-token" ])
  @ (if v.shared <> [] then [ "shared-state" ] else [])
  @ if String.trim v.case.diagnostic = "" then [ "undiagnosed" ] else []

let failing t = List.filter (fun v -> problems v <> []) t.verdicts

let ok t = t.uncovered = [] && failing t = []

let explain_status (g : Grammar.t) v =
  match v.status with
  | Covered s -> Printf.sprintf "reaches error state %d on its lookahead" s
  | Succeeds -> "the input is now accepted"
  | Ran_out s ->
      Printf.sprintf "the parser consumed every supplied token without detecting an error and wanted more (state %d)" s
  | Early { state; index } ->
      let tokens = v.case.prefix @ [ v.case.lookahead ] in
      Printf.sprintf "the parser detects an error at token %d (%s) in state %d, before the designated lookahead" index
        (List.nth tokens index) state
  | Unknown msg -> ignore g; msg

let case_json c = Suite.case_json c

let new_case (g : Grammar.t) (w : Reach.witness) =
  let prefix = names g w.prefix and lookahead = g.terminals.(w.lookahead) in
  { Suite.id = Suite.ident prefix lookahead; prefix; lookahead; diagnostic = "" }
