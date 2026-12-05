type cell = { state : int; symbol : Grammar.symbol option; first : int; last : int; visit : int }

type action =
  | Start
  | Shift of { index : int; terminal : int; source : int }
  | Reduce of { prod : int; popped : cell list; exposed : cell; default : bool }
  | Error of { index : int; terminal : int }
  | Accept of { prod : int }
  | Exhausted

type step = { action : action; stack : cell list; cursor : int; pending : int option; read : bool }

type outcome = Rejected of { state : int; index : int } | Accepted | Ran_out of { state : int }

type t = { tokens : int array; steps : step list; outcome : outcome }

let top = function c :: _ -> c | [] -> assert false

let run (g : Grammar.t) entry tokens =
  let n = Array.length tokens in
  let steps = ref [] in
  let visits = ref 0 in
  let cell state symbol first last =
    let v = !visits in
    incr visits;
    { state; symbol; first; last; visit = v }
  in
  let emit action stack cursor pending read =
    steps := { action; stack; cursor; pending; read } :: !steps
  in
  let rec go stack cursor pending =
    let s = (top stack).state in
    if g.default.(s) >= 0 then reduce stack cursor pending g.default.(s) true
    else
      match pending with
      | None -> assert false
      | Some k ->
          let t = tokens.(k) in
          if g.shift.(s).(t) >= 0 then begin
            let s' = g.shift.(s).(t) in
            let stack = cell s' (Some (Grammar.T t)) k (k + 1) :: stack in
            let cursor = k + 1 in
            let read = not g.sharp.(s') in
            if read && cursor >= n then begin
              emit (Shift { index = k; terminal = t; source = s }) stack cursor None false;
              emit Exhausted stack cursor None false;
              Ran_out { state = s' }
            end
            else begin
              let pending = if read then Some cursor else None in
              emit (Shift { index = k; terminal = t; source = s }) stack cursor pending read;
              go stack cursor pending
            end
          end
          else if g.reduce.(s).(t) >= 0 then reduce stack cursor pending g.reduce.(s).(t) false
          else begin
            emit (Error { index = k; terminal = t }) stack cursor pending false;
            Rejected { state = s; index = k }
          end
  and reduce stack cursor pending p default =
    if g.start.(p) then begin
      emit (Accept { prod = p }) stack cursor pending false;
      Accepted
    end
    else begin
      let k = Array.length g.rhs.(p) in
      let rec split i acc st = if i = 0 then (acc, st) else split (i - 1) (List.hd st :: acc) (List.tl st) in
      let popped, rest = split k [] stack in
      let exposed = top rest in
      let first, last =
        match popped with
        | [] -> (cursor, cursor)
        | c :: _ -> (c.first, (List.nth popped (k - 1)).last)
      in
      let s' = Grammar.goto g exposed.state g.lhs.(p) in
      let stack = cell s' (Some (Grammar.N g.lhs.(p))) first last :: rest in
      emit (Reduce { prod = p; popped; exposed; default }) stack cursor pending false;
      go stack cursor pending
    end
  in
  let base = cell entry None 0 0 in
  let outcome =
    if n = 0 then begin
      emit Start [ base ] 0 None false;
      emit Exhausted [ base ] 0 None false;
      Ran_out { state = entry }
    end
    else begin
      emit Start [ base ] 0 (Some 0) true;
      go [ base ] 0 (Some 0)
    end
  in
  { tokens; steps = List.rev !steps; outcome }

let tokens g names = Array.of_list (List.map (Grammar.terminal g) names)

let state step = (top step.stack).state
