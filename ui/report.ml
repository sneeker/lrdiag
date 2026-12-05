open Dom

let ( % ) = J.( % )
let tt t = el "span" ~cls:"tt" ~text:t
let strip_uncovered id = if Plates.starts_with id "uncovered: " then String.sub id 11 (String.length id - 11) else id

let leading_float s =
  let n = String.length s and i = ref 0 in
  while !i < n && match s.[!i] with '0' .. '9' | '.' | '-' -> true | _ -> false do incr i done;
  float_of_string_opt (String.sub s 0 !i)

let capitalise s = if s = "" then s else String.capitalize_ascii s

let copy value btn =
  let label = text btn in
  let done_ () =
    set_text btn "copied";
    timeout 900 (fun () -> set_text btn label)
  in
  let fallback () =
    let ta = el "textarea" in
    set ta "value" (str value);
    append (get document "body") ta;
    ignore (call ta "select" []);
    (try ignore (call document "execCommand" [ str "copy" ]); done_ () with _ -> ());
    ignore (call (get document "body") "removeChild" [ ta ])
  in
  let nav = get window "navigator" in
  if defined nav && defined (get nav "clipboard") && to_bool (get window "isSecureContext") then
    ignore (call (call (get nav "clipboard") "writeText" [ str value ]) "then" [ fn1 (fun _ -> done_ ()); fn1 (fun _ -> fallback ()) ])
  else fallback ()

let start () =
  let raw = text (byid "data") in
  let d = Yojson.Safe.from_string raw in
  let cases = Array.of_list (J.list (d % "cases")) in
  let current = ref 0 and step = ref 0 and folded = ref true and opened = Hashtbl.create 8 in
  let terminals = Hashtbl.create 64 in
  Array.iter
    (fun c ->
      List.iter (fun t -> Hashtbl.replace terminals t ()) (J.strings (c % "events" % "tokens"));
      List.iter (fun t -> Hashtbl.replace terminals t ()) (J.strings (c % "events" % "final" % "expected")))
    cases;
  set_text (byid "meta") (J.str (d % "grammar") ^ ", entry point " ^ J.str (d % "entry"));
  set_text (byid "verdict") (J.str (d % "summary"));
  let symbols box text =
    List.iteri
      (fun i w ->
        if i > 0 then append box (txt " ");
        if w = "->" then append box (txt "→")
        else if w = "." then append box (txt "•")
        else if w = "ε" then append box (txt "ε")
        else append box (el "span" ~cls:(if Hashtbl.mem terminals w || Plates.terminal w then "tt" else "nt") ~text:w))
      (String.split_on_char ' ' text);
    box
  in
  let steps c = Array.of_list (J.list (c % "events" % "steps")) in
  let initial c =
    let s = steps c in
    let r = ref (Array.length s - 1) in
    (try
       for i = Array.length s - 1 downto 0 do
         if J.str (s.(i) % "kind") = "error" then begin
           r := i;
           raise Exit
         end
       done
     with Exit -> ());
    !r
  in
  let runs c = Array.of_list (List.map (fun r -> (J.int (J.nth r 0), J.int (J.nth r 1))) (J.list (c % "runs"))) in
  let run_of c i =
    let rs = runs c in
    let r = ref (-1) in
    Array.iteri (fun k (a, b) -> if !r < 0 && i >= a && i <= b then r := k) rs;
    !r
  in
  let has_folded c = not (J.null (c % "folded")) in
  let rep c v = if !folded && has_folded c then match J.opt_int (c % "rep" % string_of_int v) with Some r -> r | None -> v else v in
  let life c =
    let born = Hashtbl.create 32 and gone = Hashtbl.create 32 in
    Array.iteri
      (fun i s ->
        List.iter (fun x -> let v = J.int (x % "visit") in if not (Hashtbl.mem born v) then Hashtbl.replace born v i) (J.list (s % "stack"));
        List.iter (fun x -> Hashtbl.replace gone (J.int (x % "visit")) i) (J.list (s % "popped")))
      (steps c);
    (born, gone)
  in
  let reveal box e =
    if defined (get box "getBoundingClientRect") && defined (get e "getBoundingClientRect") then begin
      let b = call box "getBoundingClientRect" [] and r = call e "getBoundingClientRect" [] in
      let f o k = to_float (get o k) in
      let scroll k by = set box k (float (to_float (get box k) +. by)) in
      if f r "top" < f b "top" then scroll "scrollTop" (-.(f b "top" -. f r "top" +. 12.))
      else if f r "bottom" > f b "bottom" then scroll "scrollTop" (f r "bottom" -. f b "bottom" +. 12.);
      if f r "left" < f b "left" then scroll "scrollLeft" (-.(f b "left" -. f r "left" +. 12.))
      else if f r "right" > f b "right" then scroll "scrollLeft" (f r "right" -. f b "right" +. 12.)
    end
  in
  let highlight () =
    let c = cases.(!current) in
    let s = (steps c).(!step) in
    match first (byid "svg") "svg" with
    | None -> ()
    | Some svg ->
        let born, gone = life c in
        let kind = J.str (s % "kind") in
        let terminal = kind = "error" || kind = "exhausted" || kind = "accept" in
        let in_stack = Hashtbl.create 16 in
        List.iter (fun x -> Hashtbl.replace in_stack (rep c (J.int (x % "visit"))) ()) (J.list (s % "stack"));
        List.iter
          (fun g ->
            List.iter (remove_class g) [ "future"; "gone"; "stack"; "cur" ];
            let i = id g in
            if i = "err" || i = "out" || i = "acc" then add_class g (if terminal then "cur" else "future")
            else
              match Plates.suffix i with
              | Some v ->
                  let b = Hashtbl.find_opt born v in
                  let same_run = match b with Some b -> !folded && run_of c b >= 0 && run_of c b = run_of c !step | None -> false in
                  if (match b with Some b -> b > !step | None -> false) && not same_run then add_class g "future"
                  else if Hashtbl.mem in_stack v then add_class g (if v = rep c (J.int (s % "visit")) && not terminal then "cur" else "stack")
                  else (match Hashtbl.find_opt gone v with Some gk when gk <= !step -> add_class g "gone" | _ -> ())
              | None -> ())
          (all svg "g.node");
        List.iter
          (fun g ->
            remove_class g "sel";
            remove_class g "future";
            match Plates.suffix (id g) with
            | Some k ->
                let r = run_of c !step in
                let hit = k = !step || (!folded && has_folded c && r >= 0 && k = snd (runs c).(r)) in
                if hit then add_class g "sel" else if k > !step then add_class g "future"
            | None -> ())
          (all svg "g.edge");
        let cur =
          match (if terminal then first svg "g.node.cur" else None) with
          | Some x -> Some x
          | None -> ( match first svg "g.edge.sel" with Some x -> Some x | None -> first svg "g.node.cur")
        in
        Option.iter (reveal (byid "svg")) cur
  in
  let strip c s =
    let st = byid "strip" in
    clear st;
    let toks = Array.of_list (J.strings (c % "events" % "tokens")) in
    let cursor = J.int (s % "cursor") and pending = J.opt_int (s % "pending") in
    let is_err = J.str (s % "kind") = "error" in
    let n = Array.length toks in
    (try
       for i = 0 to n do
         if i = cursor then begin
           let cu = el "span" ~cls:"cursor" in
           set_attr cu "role" "img";
           set_attr cu "aria-label" (Printf.sprintf "cursor after %d consumed tokens" cursor);
           append st cu
         end;
         if i = n then raise Exit;
         let cls =
           if i < cursor then "tok done"
           else if pending = Some i || (is_err && J.int (s % "index") = i) then if is_err then "tok pend bad" else "tok pend"
           else "tok later"
         in
         let t = el "span" ~cls ~text:toks.(i) in
         set t "title" (str (Printf.sprintf "token %d" i));
         append st t
       done
     with Exit -> ())
  in
  let cell x =
    let dv = el "span" ~cls:"cell" in
    (match J.opt_str (x % "symbol") with
    | Some sym -> append dv (el "span" ~cls:(if Hashtbl.mem terminals sym then "tt" else "nt") ~text:sym)
    | None -> append dv (txt ""));
    let sub = el "sub" in
    append sub (el "b" ~text:(string_of_int (J.int (x % "state"))));
    append dv sub;
    dv
  in
  let sentence parts =
    let p = el "p" in
    append_all p parts;
    append (byid "detail") p
  in
  let detail c s =
    clear (byid "detail");
    let toks = Array.of_list (J.strings (c % "events" % "tokens")) in
    let tok_at k = match k with Some k when k < Array.length toks -> tt toks.(k) | _ -> txt "" in
    let n k = string_of_int (J.int (s % k)) in
    let pending = J.opt_int (s % "pending") in
    (match J.str (s % "kind") with
    | "start" -> sentence [ txt ("The parser starts in state " ^ n "state" ^ ".") ]
    | "shift" ->
        sentence [ txt "It shifts "; tt (J.str (s % "terminal")); txt (", token " ^ n "index" ^ ", and moves from state " ^ n "from" ^ " to state " ^ n "state" ^ ".") ]
    | "reduce" ->
        let dflt = J.bool (s % "default") in
        sentence
          ([ txt "It reduces "; symbols (el "span") (J.str (s % "production")) ]
          @ if dflt then [ txt " by default, without consulting the lookahead." ] else [ txt " on the lookahead "; tok_at pending; txt "." ]);
        let popped = J.length (s % "popped") in
        sentence
          [
            txt (Printf.sprintf "It pops %d %s, exposes state %d and follows its goto on " popped (if popped = 1 then "cell" else "cells") (J.int (s % "exposed" % "state")));
            el "span" ~cls:"nt" ~text:(J.str (s % "lhs"));
            txt (" to state " ^ n "goto" ^ ".");
          ]
    | "error" -> sentence [ txt ("State " ^ n "state" ^ " has no action on "); tt (J.str (s % "terminal")); txt (", so the parser detects the error and leaves token " ^ n "index" ^ " unconsumed.") ]
    | "exhausted" -> sentence [ txt "The parser asks for another token and the supplied sequence has ended. This is not the "; tt "EOF"; txt " token." ]
    | "accept" -> sentence [ txt "The parser reduces the start production and accepts." ]
    | _ -> ());
    if J.bool (s % "read") && pending <> None then sentence [ txt "It then reads "; tok_at pending; txt " as the lookahead." ]
  in
  let label s =
    match J.str (s % "kind") with
    | "shift" -> tt (J.str (s % "terminal"))
    | "reduce" -> symbols (el "span") (J.str (s % "production"))
    | "error" ->
        let e = el "span" in
        append e (tt (J.str (s % "terminal")));
        append e (txt (" in state " ^ string_of_int (J.int (s % "state"))));
        e
    | "start" -> el "span" ~text:("state " ^ string_of_int (J.int (s % "state")))
    | _ -> el "span"
  in
  let rec show () =
    let c = cases.(!current) in
    let ss = steps c in
    let s = ss.(!step) in
    set_text (byid "count") (Printf.sprintf "Figure 1. Replay of the input, step %d of %d: %s." !step (Array.length ss - 1) (J.str (s % "kind")));
    set_text (byid "stephead") (Printf.sprintf "Step %d" !step);
    strip c s;
    detail c s;
    let st = byid "stack" in
    clear st;
    append st (el "span" ~text:"Stack: ");
    List.iter (fun x -> append st (cell x)) (J.list (s % "stack"));
    rows c;
    highlight ()
  and row c k =
    let s = (steps c).(k) in
    let r = el "tr" ~cls:(if k = !step then "row sel" else "row") in
    append r (el "td" ~cls:"n" ~text:(string_of_int k));
    append r (el "td" ~cls:"k" ~text:(J.str (s % "kind")));
    let w = el "td" ~cls:"w" in
    append w (label s);
    append r w;
    onclick r (fun _ ->
        step := k;
        show ());
    r
  and rows c =
    let box = byid "steps" in
    clear box;
    let n = Array.length (steps c) and rs = runs c in
    let i = ref 0 in
    while !i < n do
      let r = run_of c !i in
      if r >= 0 && !i = fst rs.(r) then begin
        let a, b = rs.(r) in
        let is_open = Hashtbl.mem opened r || (!step >= a && !step <= b) in
        let f = el "tr" ~cls:"fold" in
        let td = el "td" ~text:(Printf.sprintf "%s%d reductions on one lookahead, steps %d to %d" (if is_open then "▾ " else "▸ ") (b - a + 1) a b) in
        set td "colSpan" (int 3);
        append f td;
        onclick f (fun _ ->
            if Hashtbl.mem opened r then Hashtbl.remove opened r else Hashtbl.replace opened r ();
            rows c);
        append box f;
        if is_open then for k = a to b do append box (row c k) done;
        i := b + 1
      end
      else begin
        append box (row c !i);
        incr i
      end
    done
  in
  let draw_graph () =
    let c = cases.(!current) and box = byid "svg" in
    let svg = if !folded && has_folded c then c % "folded" else c % "svg" in
    let fb = byid "foldbtn" in
    set fb "disabled" (bool (not (has_folded c)));
    set_text fb (if !folded && has_folded c then "unfold reductions" else "fold reductions");
    match svg with
    | `String s -> (
        set_html box s;
        match first box "svg" with
        | Some g -> (
            let cw = get box "clientWidth" in
            match attr g "width" with
            | Some w when defined cw -> (
                match leading_float w with
                | Some w ->
                    let w = w *. 4. /. 3. and cw = to_float cw in
                    if cw > 0. && w > cw && w <= cw *. 1.35 then style g "maxWidth" "100%"
                | None -> ())
            | _ -> ())
        | None -> ())
    | _ ->
        clear box;
        append box
          (el "p" ~cls:"nograph"
             ~text:(if J.bool (d % "graphviz") then "No figure for this case." else "Graphviz dot was not available when this report was generated."))
  in
  let derivation_for c =
    let box = byid "deriv" and cap = byid "derivcap" in
    clear box;
    clear cap;
    style (byid "derivfig") "display" "none";
    let plates = d % "plates" in
    if (not (J.null plates)) && J.str (c % "events" % "outcome" % "kind") = "error" then begin
      let st = J.int (c % "events" % "final" % "state") in
      let pc = List.fold_left (fun acc x -> if J.int (x % "state") = st then Some x else acc) None (J.list (plates % "cases")) in
      match pc with
      | Some pc -> (
          match pc % "derivation" % "graph" % "svg" with
          | `String svg ->
              set_html box svg;
              style (byid "derivfig") "display" "";
              let n = J.length (pc % "derivation" % "steps") in
              append cap (txt "Figure 2. Derivation of ");
              append cap (tt (String.concat " " (J.strings (pc % "tokens"))));
              append cap
                (txt
                   (Printf.sprintf ", the shortest input that reaches state %d%s" st
                      (if n > 0 then Printf.sprintf ", assembled from %d %s" n (if n = 1 then "edge fact." else "edge facts.")
                       else "; it shifts every token without a reduction.")))
          | _ -> ())
      | None -> ()
    end
  in
  let rec nav () =
    let n = byid "cases" in
    clear n;
    List.iter
      (fun (g, title) ->
        let list = List.filter (fun (c, _) -> J.str (c % "group") = g) (List.mapi (fun i c -> (c, i)) (Array.to_list cases)) in
        if list <> [] then begin
          append n (el "h3" ~text:(Printf.sprintf "%s (%d)" title (List.length list)));
          List.iter
            (fun (c, i) ->
              let b = el "button" ~cls:(if i = !current then "case sel" else "case") in
              append b (tt (strip_uncovered (J.str (c % "id"))));
              onclick b (fun _ -> select i);
              append n b)
            list
        end)
      [ ("uncovered", "Uncovered"); ("failing", "Failing"); ("covered", "Covered") ]
  and select i =
    current := i;
    let c = cases.(i) in
    step := initial c;
    Hashtbl.reset opened;
    nav ();
    let t = byid "title" in
    clear t;
    append t (txt (if J.str (c % "group") = "uncovered" then "Uncovered state " else "Case "));
    append t (tt (strip_uncovered (J.str (c % "id"))));
    let problems = J.strings (c % "problems") in
    set_text (byid "tags") (if List.exists (fun p -> p <> "uncovered") problems then "(" ^ String.concat ", " problems ^ ")" else "");
    let m = J.str (c % "message") in
    set_text (byid "message") (if m = "" then "" else capitalise m ^ ".");
    let cm = byid "cmds" in
    clear cm;
    let rows = ("replay", J.str (c % "command")) :: (match J.opt_str (c % "snippet") with Some s -> [ ("new case", s) ] | None -> []) in
    List.iter
      (fun (k, v) ->
        append cm (el "dt" ~text:k);
        append cm (el "dd" ~text:v);
        let dd = el "dd" in
        let b = el "button" ~cls:"link" ~text:"copy" in
        onclick b (fun _ -> copy v b);
        append dd b;
        append cm dd)
      rows;
    let s = byid "saved" in
    clear s;
    (match J.opt_str (c % "diagnostic") with
    | Some dg when String.trim dg <> "" -> append s (el "blockquote" ~text:dg)
    | Some _ -> append s (el "p" ~cls:"none" ~text:"This case has no diagnostic text.")
    | None -> append s (el "p" ~cls:"none" ~text:"No case reaches this state yet."));
    let now = byid "now" in
    clear now;
    let f = c % "events" % "final" and o = c % "events" % "outcome" in
    (if J.str (o % "kind") = "accepted" then append now (el "p" ~text:"The input is accepted.")
     else begin
       append now
         (el "p"
            ~text:
              (Printf.sprintf "%s%d, whose items are"
                 (if J.str (o % "kind") = "error" then "The error is detected in state " else "The tokens run out in state ")
                 (J.int (f % "state"))));
       let ul = el "ul" ~cls:"items" in
       List.iter (fun it -> append ul (symbols (el "li") it)) (J.strings (f % "items"));
       append now ul;
       let expected = J.strings (f % "expected") in
       if expected <> [] then begin
         let p = el "p" ~text:"It accepts " in
         let n = List.length expected in
         List.iteri
           (fun k t ->
             if k > 0 then append p (txt (if k = n - 1 then " and " else ", "));
             append p (tt t))
           expected;
         append p (txt ".");
         append now p
       end
     end);
    folded := has_folded c;
    derivation_for c;
    draw_graph ();
    show ()
  in
  let move dl =
    let n = Array.length (steps cases.(!current)) in
    step := max 0 (min (n - 1) (!step + dl));
    show ()
  in
  onclick (byid "prev") (fun _ -> move (-1));
  onclick (byid "next") (fun _ -> move 1);
  let toggle_fold () =
    folded := not !folded;
    draw_graph ();
    show ()
  in
  onclick (byid "foldbtn") (fun _ -> toggle_fold ());
  on document "keydown" (fun e ->
      let t = target e in
      let tn = if defined t && defined (get t "tagName") then tag t else "" in
      if tn <> "input" && tn <> "textarea" then
        match key e with
        | "ArrowLeft" | "k" -> move (-1); prevent e
        | "ArrowRight" | "j" -> move 1; prevent e
        | "Home" -> step := 0; show (); prevent e
        | "End" -> move 1_000_000_000; prevent e
        | "[" -> select (max 0 (!current - 1))
        | "]" -> select (min (Array.length cases - 1) (!current + 1))
        | "f" -> if has_folded cases.(!current) then toggle_fold ()
        | _ -> ());
  let hash () =
    let h = to_string (get (get window "location") "hash") in
    let h = if h <> "" && h.[0] = '#' then String.sub h 1 (String.length h - 1) else h in
    List.filter_map
      (fun kv ->
        match String.index_opt kv '=' with
        | Some i -> Some (String.sub kv 0 i, to_string (call global "decodeURIComponent" [ str (String.sub kv (i + 1) (String.length kv - i - 1)) ]))
        | None -> if kv = "" then None else Some (kv, ""))
      (String.split_on_char '&' h)
  in
  let from_hash () =
    let h = hash () in
    let i = ref 0 in
    (match List.assoc_opt "case" h with
    | Some want -> Array.iteri (fun k c -> let id = J.str (c % "id") in if id = want || id = "uncovered: " ^ want then i := k) cases
    | None -> ());
    select !i;
    match Option.bind (List.assoc_opt "step" h) int_of_string_opt with
    | Some k ->
        let n = Array.length (steps cases.(!i)) in
        step := max 0 (min (n - 1) k);
        show ()
    | None -> ()
  in
  let api =
    obj
      [
        ("data", parse_json raw);
        ("select", fn1 (fun i -> select (to_int i)));
        ("go", fn1 (fun k -> step := to_int k; show ()));
        ("fold", fn1 (fun b -> folded := to_bool b; draw_graph (); show ()));
        ( "state",
          fn0 (fun () ->
              let c = cases.(!current) in
              let s = (steps c).(!step) in
              let strip =
                String.concat " "
                  (List.map
                     (fun e -> if to_string (get e "className") = "cursor" then "|" else text (get e "firstChild"))
                     (array (get (byid "strip") "children")))
              in
              obj
                [
                  ("case", int !current);
                  ("step", int !step);
                  ("cursor", int (J.int (s % "cursor")));
                  ("pending", match J.opt_int (s % "pending") with Some p -> int p | None -> null);
                  ("stack", Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.array (Array.of_list (List.map (fun x -> J.int (x % "state")) (J.list (s % "stack"))))));
                  ("strip", str strip);
                  ( "stackShown",
                    Js_of_ocaml.Js.Unsafe.inject
                      (Js_of_ocaml.Js.array (Array.of_list (List.map (fun b -> int_of_string (text b)) (all document "#stack .cell b")))) );
                ]) );
      ]
  in
  set window "lrdiag" api;
  let figures () =
    Option.iter (fun p -> style p "display" "none") (first document ".page");
    let root = el "div" ~cls:"figs" in
    append (get document "body") root;
    match d % "plates" with
    | `Null -> append root (el "p" ~cls:"nograph" ~text:"Graphviz dot was not available when this report was generated.")
    | p ->
        let t = Plates.create root p in
        set api "plates"
          (obj
             [
               ("choose", fn1 (fun i -> t.choose (to_int i)));
               ("step", fn1 (fun k -> t.step (to_int k)));
               ("pause", fn1 (fun b -> t.pause (to_bool b)));
               ("seek", Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.wrap_callback (fun i k -> t.seek (to_int i) (to_int k))));
               ("figures", fn0 (fun () -> Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.array (Array.of_list (List.map (fun (x : Plates.fig) -> obj [ ("n", int x.n); ("k", int x.k) ]) (t.figures ()))))));
             ])
  in
  if Array.length cases > 0 then if List.mem_assoc "figures" (hash ()) then figures () else from_hash ()
