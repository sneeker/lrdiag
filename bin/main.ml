open Cmdliner
open Lrdiag

let fail code fmt = Printf.ksprintf (fun s -> prerr_endline ("lrdiag: " ^ s); code) fmt

let guard f =
  try f () with
  | Grammar.Unsupported msg -> fail 3 "unsupported grammar: %s" msg
  | Grammar.Invalid msg -> fail 2 "%s" msg
  | Suite.Malformed msg -> fail 2 "%s" msg
  | Dot.Missing msg -> fail 4 "%s" msg
  | Sys_error msg -> fail 2 "%s" msg

let peak () =
  try
    In_channel.with_open_text "/proc/self/status" (fun ic ->
        let rec go () =
          match In_channel.input_line ic with
          | None -> "unknown"
          | Some l when String.starts_with ~prefix:"VmHWM:" l -> String.trim (String.sub l 6 (String.length l - 6))
          | Some _ -> go ()
        in
        go ())
  with Sys_error _ -> "unknown"

let write file text = Out_channel.with_open_bin file (fun oc -> Out_channel.output_string oc text)

let cmly = Arg.(required & pos 0 (some string) None & info [] ~docv:"GRAMMAR" ~doc:"The .cmly file menhir wrote with --cmly, or a .mly grammar, which lrdiag compiles to an LALR(1) automaton itself.")

let start = Arg.(value & opt (some string) None & info [ "start" ] ~docv:"SYMBOL" ~doc:"The %start symbol to analyse.")

let init_cmd =
  let out = Arg.(value & opt string "-" & info [ "out"; "o" ] ~docv:"FILE" ~doc:"Write the suite here (default: stdout).") in
  let force = Arg.(value & flag & info [ "force" ] ~doc:"Overwrite an existing suite file.") in
  let stats = Arg.(value & flag & info [ "stats" ] ~doc:"Print analysis statistics on stderr.") in
  let run file start out force stats =
    guard @@ fun () ->
    if out <> "-" && Sys.file_exists out && not force then
      fail 2 "%s exists; check it with lrdiag check, or pass --force to regenerate it" out
    else begin
      let t0 = Unix.gettimeofday () in
      let g = Grammar.read file in
      let entry, s = Grammar.select g start in
      let r = Reach.analyse g s in
      let cases = List.map (Check.new_case g) r.witnesses in
      let ids = Suite.unique (List.map (fun (c : Suite.case) -> c.id) cases) in
      let cases = List.map2 (fun (c : Suite.case) id -> { c with id }) cases ids in
      Suite.write out { Suite.entry; cases };
      if stats then
        Printf.eprintf
          "grammar %s\nentry %s\nmenhir %s\nlr1 states %d\nterminals %d\nreachable error states %d\nreachable (state, lookahead) error pairs %d\ntrie nodes %d\nfacts %d\nedges %d\nelapsed %.3fs\npeak rss %s\n"
          file entry Grammar.version g.states (Array.length g.real) (List.length r.witnesses) (List.length r.pairs) r.nodes
          r.facts r.edges
          (Unix.gettimeofday () -. t0) (peak ());
      if out <> "-" then Printf.eprintf "wrote %d cases to %s\n" (List.length cases) out;
      0
    end
  in
  Cmd.v
    (Cmd.info "init" ~doc:"Generate one shortest failing token sequence per reachable error state.")
    Term.(const run $ cmly $ start $ out $ force $ stats)

let check_cmd =
  let suite = Arg.(required & pos 1 (some string) None & info [] ~docv:"SUITE" ~doc:"The diagnostics.json suite.") in
  let report = Arg.(value & opt (some string) None & info [ "report" ] ~docv:"FILE" ~doc:"Also write a self-contained HTML report.") in
  let json = Arg.(value & flag & info [ "json" ] ~doc:"Print the result as versioned JSON on stdout.") in
  let verbose = Arg.(value & flag & info [ "verbose"; "v" ] ~doc:"Also list passing cases beside their saved diagnostics.") in
  let run file suite start report json verbose =
    guard @@ fun () ->
    let g = Grammar.read file in
    let s = Suite.read suite in
    let entry = match start with Some e -> e | None -> s.entry in
    if entry <> s.entry then fail 2 "%s was generated for --start %s, not %s" suite s.entry entry
    else begin
      let t = Check.run ~cmly:file g entry s in
      if json then print_string (Yojson.Safe.pretty_to_string (Text.json t) ^ "\n") else Text.check stdout ~verbose t;
      Option.iter
        (fun f ->
          write f (Text.report t);
          if not (Dot.available ()) then prerr_endline "lrdiag: graphviz dot not found, the report has no graphs";
          Printf.eprintf "report written to %s\n" f)
        report;
      if Check.ok t then 0 else 1
    end
  in
  Cmd.v
    (Cmd.info "check" ~doc:"Replay a diagnostic suite and look for uncovered error states."
       ~exits:
         [
           Cmd.Exit.info 0 ~doc:"every reachable error state is covered and every case passes";
           Cmd.Exit.info 1 ~doc:"some case fails or some reachable error state is uncovered";
           Cmd.Exit.info 2 ~doc:"bad input: missing file, malformed suite, unknown entry point";
           Cmd.Exit.info 3 ~doc:"the grammar configuration is unsupported";
         ])
    Term.(const run $ cmly $ suite $ start $ report $ json $ verbose)

let explain_cmd =
  let tokens = Arg.(value & flag & info [ "tokens" ] ~doc:"The remaining positional arguments are terminal names.") in
  let names = Arg.(value & pos_right 0 string [] & info [] ~docv:"TOKEN") in
  let dot = Arg.(value & opt (some string) None & info [ "dot" ] ~docv:"FILE" ~doc:"Write the replay graph as Graphviz DOT.") in
  let svg = Arg.(value & opt (some string) None & info [ "svg" ] ~docv:"FILE" ~doc:"Lay the graph out with dot and write SVG.") in
  let html = Arg.(value & opt (some string) None & info [ "html" ] ~docv:"FILE" ~doc:"Write a self-contained HTML viewer.") in
  let json = Arg.(value & flag & info [ "json" ] ~doc:"Print the event stream as versioned JSON.") in
  let diagnostic = Arg.(value & opt (some string) None & info [ "diagnostic" ] ~docv:"TEXT" ~doc:"Diagnostic text to show in exports.") in
  let run file start _ names dot svg html json diagnostic =
    guard @@ fun () ->
    let g = Grammar.read file in
    let entry, s = Grammar.select g start in
    let r = Replay.run g s (Replay.tokens g names) in
    if json then
      print_string
        (Yojson.Safe.pretty_to_string (`Assoc [ ("lrdiag", `Int 1); ("command", `String "explain"); ("replay", Events.replay g ~entry r) ])
        ^ "\n")
    else Text.explain stdout g ~entry r;
    let source = lazy (Dot.render ?diagnostic g ~entry r) in
    Option.iter (fun f -> write f (Lazy.force source)) dot;
    Option.iter (fun f -> write f (Dot.svg (Lazy.force source))) svg;
    Option.iter
      (fun f ->
        let c =
          {
            Html.id = String.concat " " names;
            group = "covered";
            problems = [];
            message = "";
            designated = None;
            diagnostic;
            replay = r;
            command = Check.command file entry names;
            snippet = None;
          }
        in
        write f
          (Html.page ~title:("lrdiag explain · " ^ entry) ~grammar:file ~entry ~verdict:`Null
             ~summary:(match r.outcome with Replay.Rejected _ -> "syntax error" | Replay.Accepted -> "accepted" | Replay.Ran_out _ -> "out of tokens")
             ~graphviz:(Dot.available ()) [ Html.case_json g ~entry c ]))
      html;
    0
  in
  Cmd.v
    (Cmd.info "explain" ~doc:"Replay a token sequence and show every parser step up to the first error.")
    Term.(const run $ cmly $ start $ tokens $ names $ dot $ svg $ html $ json $ diagnostic)

let figures_cmd =
  let out = Arg.(required & opt (some string) None & info [ "out"; "o" ] ~docv:"DIR" ~doc:"Write the figures into this directory.") in
  let formats = Arg.(value & opt (list (enum [ ("svg", "svg"); ("pdf", "pdf"); ("dot", "dot") ])) [ "svg"; "pdf" ] & info [ "format"; "f" ] ~docv:"FORMATS" ~doc:"Comma-separated formats among svg, pdf and dot.") in
  let run file start out formats =
    guard @@ fun () ->
    let g = Grammar.read file in
    let entry, s = Grammar.select g start in
    let a = Reach.analyse g s in
    if not (Sys.file_exists out) then Sys.mkdir out 0o755;
    let count = ref 0 in
    let emit name source =
      List.iter
        (fun f ->
          let path = Filename.concat out (name ^ "." ^ f) in
          write path (match f with "svg" -> Dot.svg source | "pdf" -> Dot.pdf source | _ -> source);
          incr count)
        formats
    in
    let pad = Dot.digits g in
    let errors = List.map (fun (w : Reach.witness) -> w.state) a.witnesses in
    Option.iter (emit "search") (Dot.search_tree g ~errors ~settled:a.settled);
    let stars = Hashtbl.create 16 in
    List.iter
      (fun (w : Reach.witness) ->
        let base = Printf.sprintf "state-%0*d" pad w.state in
        let r = Replay.run g s (Array.append w.prefix [| w.lookahead |]) in
        emit (base ^ "-replay") (Dot.render ~standalone:false g ~entry r);
        let d = Derive.build g s w in
        let source, order = Dot.derivation g ~entry d in
        emit (base ^ "-derivation") source;
        List.iter (fun (_, prod, src, nt, _) -> Hashtbl.replace stars (src, nt, prod) ()) order)
      a.witnesses;
    Hashtbl.iter
      (fun (source, nt, prod) () -> emit (Printf.sprintf "star-%0*d-p%d" pad source prod) (Dot.star g ~source ~nt ~prod))
      stars;
    Printf.eprintf "wrote %d files for %d error states to %s\n" !count (List.length a.witnesses) out;
    0
  in
  Cmd.v
    (Cmd.info "figures" ~doc:"Write the search tree, and a replay, a derivation and the stars of every shortest witness, as standalone figures."
       ~exits:(Cmd.Exit.info 4 ~doc:"graphviz dot is not available" :: Cmd.Exit.defaults))
    Term.(const run $ cmly $ start $ out $ formats)

let () =
  Gc.set { (Gc.get ()) with minor_heap_size = 8 * 1024 * 1024; space_overhead = 120 };
  let doc = "find menhir error states that lack a diagnostic test" in
  let cmd = Cmd.group (Cmd.info "lrdiag" ~version:"0.1.0" ~doc) [ init_cmd; check_cmd; explain_cmd; figures_cmd ] in
  exit
    (match Cmd.eval_value' cmd with
     | `Exit code -> if code = Cmd.Exit.cli_error then 2 else code
     | `Ok code -> code)
