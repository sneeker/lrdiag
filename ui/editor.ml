open Dom

let ( % ) = J.( % )

let compile ?start text =
  match Lrcore.Plate.compile ?start text with
  | j -> Ok j
  | exception Lrcore.Grammar.Unsupported m -> Error ("unsupported grammar: " ^ m)
  | exception Lrcore.Grammar.Invalid m -> Error m
  | exception Stack_overflow -> Error "the grammar is too deep for the in-browser compiler"

let escape b c =
  match c with
  | '&' -> Buffer.add_string b "&amp;"
  | '<' -> Buffer.add_string b "&lt;"
  | '>' -> Buffer.add_string b "&gt;"
  | c -> Buffer.add_char b c

let upper c = c >= 'A' && c <= 'Z'
let lower c = (c >= 'a' && c <= 'z') || c = '_'
let digit c = c >= '0' && c <= '9'
let word c = upper c || lower c || digit c
let space c = c = ' ' || c = '\t' || c = '\n' || c = '\r'

let highlight s =
  let n = String.length s and b = Buffer.create (String.length s * 2) in
  let at i = if i < n then s.[i] else '\000' in
  let starts i p = i + String.length p <= n && String.sub s i (String.length p) = p in
  let upto i stop = match Plates.split_on (String.sub s i (n - i)) stop with x :: _ :: _ -> i + String.length x + String.length stop | _ -> n in
  let span cls i j =
    Buffer.add_string b ("<span class=\"hl-" ^ cls ^ "\">");
    String.iter (escape b) (String.sub s i (j - i));
    Buffer.add_string b "</span>";
    j
  in
  let run p i = let j = ref i in while !j < n && p s.[!j] do incr j done; !j in
  let rec go i =
    if i < n then
      go
        (match s.[i] with
        | '{' ->
            let d = ref 0 and j = ref i and fin = ref false in
            while !j < n && not !fin do
              (match s.[!j] with '{' -> incr d | '}' -> decr d; if !d = 0 then fin := true | _ -> ());
              incr j
            done;
            span "a" i !j
        | '/' when at (i + 1) = '*' -> span "c" i (upto (i + 2) "*/")
        | '/' when at (i + 1) = '/' -> span "c" i (match String.index_from_opt s i '\n' with Some j -> j | None -> n)
        | '(' when at (i + 1) = '*' -> span "c" i (upto (i + 2) "*)")
        | '%' when at (i + 1) = '{' -> span "a" i (upto (i + 2) "%}")
        | '%' when at (i + 1) = '%' -> span "d" i (i + 2)
        | '%' when at (i + 1) >= 'a' && at (i + 1) <= 'z' || at (i + 1) = '_' -> span "d" i (run (fun c -> (c >= 'a' && c <= 'z') || c = '_') (i + 1))
        | '<' -> (
            let j = ref (i + 1) and stop = ref false in
            while not !stop do
              if starts !j "->" then j := !j + 2
              else match at !j with '<' | '>' | '\n' | '\000' -> stop := true | _ -> incr j
            done;
            match at !j with
            | '>' -> span "ty" i (!j + 1)
            | _ -> escape b '<'; i + 1)
        | c when upper c ->
            let j = run (fun c -> upper c || digit c || c = '_') i in
            if lower (at j) then begin
              String.iter (escape b) (String.sub s i (j - i));
              j
            end
            else span "t" i j
        | c when lower c ->
            let j = run (fun c -> word c || c = '\'') i in
            let k = run space j in
            span (if at k = '=' && at (k + 1) <> '=' && k + 1 < n then "x" else "n") i j
        | '|' | ':' | ';' -> span "p" i (i + 1)
        | c -> escape b c; i + 1)
  in
  go 0;
  Buffer.add_char b '\n';
  Buffer.contents b

let rec render viz : J.t -> J.t = function
  | `Assoc [ ("dot", `String s) ] ->
      let opts = obj [ ("format", str "svg"); ("engine", str "dot") ] in
      `Assoc [ ("dot", `String s); ("svg", `String (to_string (call viz "renderString" [ str s; opts ]))) ]
  | `Assoc kvs -> `Assoc (List.map (fun (k, v) -> (k, render viz v)) kvs)
  | `List l -> `List (List.map (render viz) l)
  | j -> j

let start () =
  let examples = List.map (fun x -> (J.str (J.nth x 0), J.str (J.nth x 1))) (J.list (Yojson.Safe.from_string (text (byid "examples")))) in
  let src = byid "src" and gutter = byid "gutter" and status = byid "status" and hl = byid "hl" in
  let editor = Option.get (first document ".editor") in
  let example = byid "example" and entry = byid "entry" in
  let sized = ref false and chord = ref false in
  let value () = to_string (get src "value") in
  let line_count () = List.length (String.split_on_char '\n' (value ())) in
  let say ?(bad = false) s =
    set status "className" (str (if bad then "minibuffer bad" else "minibuffer"));
    set_text status s
  in
  let caret () =
    let v = value () and pos = to_int (get src "selectionStart") in
    let line = List.length (String.split_on_char '\n' (String.sub v 0 (min pos (String.length v)))) and n = line_count () in
    List.iteri (fun i c -> set c "className" (str (if i + 1 = line then "cur" else ""))) (array (get gutter "children"));
    let cs = call global "getComputedStyle" [ src ] in
    let px k = Option.value ~default:0. (Report.leading_float (to_string (get cs k))) in
    style (byid "hlline") "top" (Printf.sprintf "%fpx" (px "paddingTop" +. (Float.of_int (line - 1) *. px "lineHeight") -. to_float (get src "scrollTop")));
    let scroll = to_float (get src "scrollTop") and room = to_float (get src "scrollHeight") -. to_float (get src "clientHeight") in
    set_text (byid "pos")
      (Printf.sprintf "%s L%d" (if n <= 26 then "All" else Printf.sprintf "%d%%" (Float.to_int (Float.round (100. *. scroll /. Float.max 1. room)))) line)
  in
  let sync () =
    set hl "scrollTop" (get src "scrollTop");
    set hl "scrollLeft" (get src "scrollLeft");
    set gutter "scrollTop" (get src "scrollTop");
    caret ()
  in
  let lines () =
    let n = line_count () in
    clear gutter;
    for i = 1 to n do
      append gutter (el "span" ~text:(Printf.sprintf "%d\n" i))
    done;
    set_html hl (highlight (value ()));
    if not !sized then style editor "height" (Printf.sprintf "%fpx" ((Float.of_int (min (max n 4) 26) *. 13. *. 1.7) +. 18.));
    sync ()
  in
  let fit sel =
    let o = get sel "selectedOptions" in
    let len = if defined o && to_int (get o "length") > 0 then String.length (text (Js_of_ocaml.Js.Unsafe.get o 0)) else 1 in
    style sel "width" (Printf.sprintf "%dch" len)
  in
  let viz = call (get global "Viz") "instance" [] in
  let now () = to_float (call (get global "performance") "now" []) in
  let go () =
    let name = match array (get example "selectedOptions") with o :: _ -> text o | [] -> "grammar" in
    say ("Compiling " ^ name ^ ".mly...");
    timeout 10 (fun () ->
        let t0 = now () in
        let want = to_string (get entry "value") in
        match compile ?start:(if want = "" then None else Some want) (value ()) with
        | Error m -> say ~bad:true ("error: " ^ m)
        | Ok p ->
            let entries = J.strings (p % "entries") in
            let have = List.map (fun o -> to_string (get o "value")) (array (get entry "options")) in
            if have <> entries then begin
              clear entry;
              List.iter
                (fun e ->
                  let o = el "option" ~text:e in
                  set o "value" (str e);
                  append entry o)
                entries
            end;
            set entry "value" (str (J.str (p % "entry")));
            fit entry;
            let t1 = now () in
            ignore
              (call
                 (call viz "then"
                    [
                      fn1 (fun v ->
                          ignore (Plates.create (byid "out") (render v p));
                          set_text (byid "flag") "-:---";
                          say
                            (Printf.sprintf "Compiled: %d LALR(1) states, %d reachable error states (%d ms)" (J.int (p % "states")) (J.length (p % "errors"))
                               (Float.to_int (Float.round (t1 -. t0)))));
                    ])
                 "catch"
                 [ fn1 (fun e -> say ~bad:true ("graphviz: " ^ to_string (call e "toString" []))) ]))
  in
  on editor "mousedown" (fun e -> if Js_of_ocaml.Js.Unsafe.equals (target e) editor then sized := true);
  on src "input" (fun _ ->
      set_text (byid "flag") "-:**-";
      lines ());
  List.iter (fun ev -> on src ev (fun _ -> caret ())) [ "keyup"; "click"; "select" ];
  on src "scroll" (fun _ -> sync ());
  on src "keydown" (fun e ->
      let k = key e and ctrl = to_bool (get e "ctrlKey") || to_bool (get e "metaKey") in
      if k = "Tab" then begin
        prevent e;
        let a = get src "selectionStart" in
        ignore (call src "setRangeText" [ str "  "; a; get src "selectionEnd"; str "end" ]);
        lines ()
      end
      else if k = "Enter" && ctrl then begin
        prevent e;
        go ()
      end
      else if to_bool (get e "ctrlKey") && (k = "c" || k = "C") && to_int (get src "selectionStart") = to_int (get src "selectionEnd") then begin
        prevent e;
        if !chord then begin
          chord := false;
          go ()
        end
        else begin
          chord := true;
          say "C-c-"
        end
      end
      else if !chord && k <> "Control" then begin
        chord := false;
        say ""
      end);
  List.iteri
    (fun i (name, _) ->
      let o = el "option" ~text:name in
      set o "value" (int i);
      append example o)
    examples;
  let load i =
    sized := false;
    set src "value" (str (snd (List.nth examples i)));
    clear entry;
    fit example;
    lines ();
    go ()
  in
  on example "change" (fun _ -> load (to_int (call global "Number" [ get example "value" ])));
  on entry "change" (fun _ ->
      fit entry;
      go ());
  onclick (byid "go") (fun _ -> go ());
  if examples <> [] then load 0
