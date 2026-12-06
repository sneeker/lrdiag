module I = Config.MenhirInterpreter

let () =
  let names = List.tl (Array.to_list Sys.argv) in
  let pos = Lexing.dummy_pos in
  let rec go names i = function
    | I.InputNeeded _ as c -> (
        match names with
        | [] -> Printf.printf "out of tokens after %d\n" i
        | n :: rest -> go rest (i + 1) (I.offer c (Tokens.of_name n, pos, pos)))
    | (I.Shifting _ | I.AboutToReduce _) as c -> go names i (I.resume c)
    | I.HandlingError env -> Printf.printf "error in state %d on token %d (%s)\n" (I.current_state_number env) (i - 1) (List.nth (List.tl (Array.to_list Sys.argv)) (i - 1))
    | I.Accepted _ -> print_endline "accepted"
    | I.Rejected -> print_endline "rejected"
  in
  go names 0 (Config.Incremental.program pos)
