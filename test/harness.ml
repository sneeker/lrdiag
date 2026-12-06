type outcome = Error of int * int | Accepted | Ran_out

type obs = { stacks : int list list; outcome : outcome }

module Make (I : MenhirLib.IncrementalEngine.INCREMENTAL_ENGINE) = struct
  let pos = Lexing.dummy_pos

  let stack env =
    let rec go env acc =
      let acc = I.current_state_number env :: acc in
      match I.pop env with Some e -> go e acc | None -> acc
    in
    go env []

  let drive (c : 'a I.checkpoint) (toks : I.token array) =
    let n = Array.length toks in
    let rec go c i stacks pending =
      let snap env = if pending then stack env :: stacks else stacks in
      match c with
      | I.InputNeeded _ ->
          if i < n then go (I.offer c (toks.(i), pos, pos)) (i + 1) stacks false
          else { stacks = List.rev stacks; outcome = Ran_out }
      | I.Shifting (before, after, _) -> go (I.resume c) i (stack after :: snap before) false
      | I.AboutToReduce (env, _) -> go (I.resume c) i (snap env) true
      | I.HandlingError env ->
          { stacks = List.rev (snap env); outcome = Error (I.current_state_number env, i - 1) }
      | I.Accepted _ -> { stacks = List.rev (if pending then [ -1 ] :: stacks else stacks); outcome = Accepted }
      | I.Rejected -> assert false
    in
    go c 0 [] false

  let explore (c : 'a I.checkpoint) (alphabet : (string * I.token) list) depth record =
    let rec settle c =
      match c with
      | I.Shifting _ | I.AboutToReduce _ -> settle (I.resume c)
      | _ -> c
    in
    let rec go c prefix d =
      List.iter
        (fun (name, tok) ->
          let seq = name :: prefix in
          match settle (I.offer c (tok, pos, pos)) with
          | I.InputNeeded _ as c' -> if d + 1 < depth then go c' seq (d + 1)
          | I.HandlingError env -> record (I.current_state_number env) (List.rev seq)
          | _ -> ())
        alphabet
    in
    match settle c with
    | I.InputNeeded _ as c -> go c [] 0
    | I.HandlingError env -> record (I.current_state_number env) []
    | _ -> ()
end
