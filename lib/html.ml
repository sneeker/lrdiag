let escape = Dot.html

let script_json j =
  let s = Yojson.Safe.to_string j in
  let b = Buffer.create (String.length s + 64) in
  String.iter
    (function
      | '<' -> Buffer.add_string b "\\u003c"
      | '>' -> Buffer.add_string b "\\u003e"
      | '&' -> Buffer.add_string b "\\u0026"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let script_text s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    if !i + 8 <= n && String.lowercase_ascii (String.sub s !i 8) = "</script" then (Buffer.add_string b "<\\/script"; i := !i + 8)
    else (Buffer.add_char b s.[!i]; incr i)
  done;
  Buffer.contents b

type case = {
  id : string;
  group : string;
  problems : string list;
  message : string;
  designated : int option;
  diagnostic : string option;
  replay : Replay.t;
  command : string;
  snippet : string option;
}

let graph g ~entry ?diagnostic r =
  if not (Dot.available ()) then (`Null, `Null)
  else
    try
      let plain = Dot.inline (Dot.svg (Dot.render ~standalone:false ?diagnostic g ~entry r)) in
      let folded = if Dot.runs r = [] then `Null else `String (Dot.inline (Dot.svg (Dot.render ~fold:true ~standalone:false ?diagnostic g ~entry r))) in
      (`String plain, folded)
    with Dot.Missing _ -> (`Null, `Null)

let case_json g ~entry c =
  let svg, folded = graph g ~entry ?diagnostic:c.diagnostic c.replay in
  let _, rep = Dot.hidden c.replay in
  let names = Array.to_list (Array.map (fun t -> g.Grammar.terminals.(t)) c.replay.tokens) in
  `Assoc
    [
      ("id", `String c.id);
      ("group", `String c.group);
      ("problems", `List (List.map (fun p -> `String p) c.problems));
      ("message", `String c.message);
      ("designated", match c.designated with Some k -> `Int k | None -> `Null);
      ("diagnostic", match c.diagnostic with Some d -> `String d | None -> `Null);
      ("reproducer", `String (String.concat " " names));
      ("command", `String c.command);
      ("snippet", match c.snippet with Some s -> `String s | None -> `Null);
      ("events", Events.replay g ~entry c.replay);
      ("svg", svg);
      ("folded", folded);
      ("rep", `Assoc (Hashtbl.fold (fun k v acc -> (string_of_int k, `Int v) :: acc) rep []));
      ("runs", `List (List.map (fun (a, b) -> `List [ `Int a; `Int b ]) (Dot.runs c.replay)));
    ]

let face family weight style data =
  Printf.sprintf
    "@font-face { font-family: \"%s\"; font-weight: %s; font-style: %s; src: url(data:font/woff2;base64,%s) format(\"woff2\"); }\n"
    family weight style data

let code =
  String.concat ""
    (List.map
       (fun (style, data) ->
         Printf.sprintf
           "@font-face { font-family: \"JetBrains Mono\"; font-weight: 500; font-style: %s; src: url(data:font/ttf;base64,%s) format(\"truetype\"); }\n"
           style data)
       [ ("normal", Fonts.code); ("italic", Fonts.codeitalic) ])

let fonts =
  String.concat ""
    [
      face "Libertinus Serif" "400" "normal" Fonts.serif;
      face "Libertinus Serif" "400" "italic" Fonts.italic;
      face "Libertinus Mono" "400" "normal" Fonts.mono;
    ]

let page ?(plates = `Null) ~title ~grammar ~entry ~verdict ~summary ~graphviz cases_json =
  let data =
    `Assoc
      [
        ("lrdiag", `Int 1);
        ("title", `String title);
        ("grammar", `String grammar);
        ("entry", `String entry);
        ("verdict", verdict);
        ("summary", `String summary);
        ("graphviz", `Bool graphviz);
        ("cases", `List cases_json);
        ("plates", plates);
      ]
  in
  String.concat ""
    [
      {|<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>|};
      escape title;
      {|</title>
<style>
|};
      fonts;
      {|:root {
  --serif: "Libertinus Serif", "Linux Libertine O", Georgia, serif;
  --mono: "Libertinus Mono", "Courier New", monospace;
  --grey: #767676;
}
* { box-sizing: border-box; }
h1, h2, h3, h4, h5, h6, th, b, strong { font-weight: 400; }
html { background: #fff; }
body { margin: 0; color: #000; background: #fff; font: 17px/1.45 var(--serif); font-kerning: normal; }
code, .tt { font-family: var(--mono); font-size: 0.86em; }
.tt, .sentence .tok { text-transform: lowercase; }
a, .link { color: #000; text-decoration: underline; text-decoration-thickness: 0.5px; text-underline-offset: 2px; cursor: pointer; background: none; border: 0; padding: 0; font: inherit; }
.link:disabled { color: var(--grey); text-decoration: none; cursor: default; }
.link:focus-visible, .case:focus-visible { outline: 1px dotted #000; outline-offset: 2px; }
.page { display: grid; grid-template-columns: 15em minmax(0, 46em); gap: 3em; max-width: 66em; margin: 0 auto; padding: 2.5em 2em 4em; }
header { grid-column: 1 / -1; border-bottom: 0.5px solid #000; padding-bottom: 0.6em; }
header h1 { font-size: 1.5em; font-weight: 400; margin: 0; }
header p { margin: 0.2em 0 0; }
.sc { font-variant: small-caps; letter-spacing: 0.04em; }
nav h3 { font-size: 1em; font-weight: 400; margin: 1.2em 0 0.3em; font-variant: small-caps; letter-spacing: 0.04em; }
nav h3:first-child { margin-top: 0; }
.case { display: block; width: 100%; text-align: left; background: none; border: 0; padding: 0.1em 0 0.1em 1em; text-indent: -1em; font: inherit; color: #000; cursor: pointer; }
.case .tt { font-size: 0.88em; overflow-wrap: anywhere; }
.case.sel { color: #000; }
.case.sel::before { content: "▸ "; }
main h2 { font-size: 1.35em; font-weight: 400; margin: 0 0 0.4em; overflow-wrap: anywhere; }
main h2 .tt { font-weight: 400; }
main h4 { font-size: 1em; font-weight: 400; font-variant: small-caps; letter-spacing: 0.04em; margin: 1.4em 0 0.3em; }
p { margin: 0.4em 0; }
.tags { font-style: italic; }
.sentence { margin: 1.1em 0; text-align: center; font-family: var(--serif); font-size: 1.05em; line-height: 2.2; }
.sentence .tok { margin: 0 0.3em; white-space: nowrap; position: relative; }
.sentence .tok.later { color: var(--grey); }
.sentence .tok.pend { text-decoration: underline; text-underline-offset: 4px; }
.sentence .tok.bad { text-decoration: underline wavy; text-underline-offset: 5px; font-weight: 400; }
.sentence .cursor { font-family: var(--serif); font-size: 1.3em; margin: 0 0.1em; vertical-align: -0.05em; }
.sentence .cursor::before { content: "•"; }
blockquote { margin: 0.5em 2em; font-style: italic; white-space: pre-wrap; overflow-wrap: anywhere; }
.none { color: var(--grey); font-style: italic; }
.items { list-style: none; padding: 0; margin: 0.3em 0 0.3em 2em; }
.items li { overflow-wrap: anywhere; }
.nt { font-style: italic; }
dl.cmds { display: grid; grid-template-columns: max-content minmax(0, 1fr) max-content; gap: 0.25em 1em; margin: 0.6em 0; }
dl.cmds dt { font-style: italic; }
dl.cmds dd { margin: 0; font-family: var(--mono); font-size: 0.78em; overflow-wrap: anywhere; white-space: pre-wrap; }
figure { margin: 1.6em 0 1em; }
.svg { overflow: auto; max-height: 60vh; text-align: center; }
.svg a { text-decoration: none; }
.svg g#err ellipse, .svg g#out ellipse, .svg g#acc ellipse, .svg .edge polyline { display: none; }
.svg svg { display: inline-block; max-width: none; height: auto; }
.svg .node, .svg .edge { transition: opacity 0.15s; }
.svg .future { opacity: 0.12; }
.svg .gone { opacity: 0.35; }
.svg .stack ellipse { stroke-width: 0.9px; }
.svg .cur ellipse { fill: #d9d9d9; stroke-width: 0.9px; }
.svg .edge.sel path { stroke-width: 1.1px; }
.svg .edge.sel polygon { stroke-width: 1.1px; }
.nograph { color: var(--grey); font-style: italic; text-align: center; }
figcaption { margin-top: 0.6em; text-align: center; }
figcaption .nav { display: block; margin-top: 0.2em; }
#detail p { margin: 0.25em 0; }
.stack { line-height: 1.9; }
.stack .cell { margin-right: 0.55em; white-space: nowrap; }
.stack .cell.popped { text-decoration: line-through; }
.stack sub { font-family: var(--serif); font-size: 0.72em; }
.stack sub b { font-weight: 400; }
table.steps { border-collapse: collapse; width: 100%; margin-top: 1.4em; font-size: 0.95em; }
table.steps th, table.steps td { text-align: left; padding: 0.12em 0.6em; vertical-align: baseline; }
table.steps thead th { border-top: 1px solid #000; border-bottom: 0.5px solid #000; font-weight: 400; font-style: italic; }
table.steps tbody tr:last-child td { border-bottom: 1px solid #000; }
table.steps td.n { width: 2.5em; color: var(--grey); text-align: right; }
table.steps td.k { width: 5.5em; }
table.steps td.w { overflow-wrap: anywhere; }
table.steps tr.row { cursor: pointer; }
table.steps tr.row.sel td { background: #f4f4f4; }
table.steps tr.row.sel td.n { color: #000; }
table.steps tr.row.sel td.n::before { content: "▸ "; }
table.steps tr.fold td { font-style: italic; cursor: pointer; padding-left: 3.1em; }
.keys { color: var(--grey); font-size: 0.9em; }
.figs { max-width: 86em; margin: 0 auto; padding: 1.5em 2em 5em; }
@media (max-width: 900px) { .page { grid-template-columns: minmax(0, 1fr); } }
|};
      Plates.css;
      {|</style>
</head>
<body>
<div class="page">
<header>
  <h1><span class="sc">lrdiag</span> <span id="verdict"></span></h1>
  <p id="meta"></p>
</header>
<nav id="cases" aria-label="cases"></nav>
<main>
  <h2 id="title"></h2>
  <p><span id="message"></span> <span class="tags" id="tags"></span></p>
  <div class="sentence" id="strip" aria-label="token sequence"></div>
  <h4>Saved diagnostic</h4>
  <div id="saved"></div>
  <h4>Where the parser stops</h4>
  <div id="now"></div>
  <dl class="cmds" id="cmds"></dl>
  <figure>
    <div class="svg" id="svg"></div>
    <figcaption>
      <span id="count"></span>
      <span class="nav"><button class="link" id="prev">previous</button> · <button class="link" id="next">next</button> · <button class="link" id="foldbtn">fold reductions</button></span>
      <span class="keys">keys: left and right arrows step, [ and ] change case, f folds</span>
    </figcaption>
  </figure>
  <figure id="derivfig" style="display:none">
    <div class="svg" id="deriv"></div>
    <figcaption id="derivcap"></figcaption>
  </figure>
  <h4 id="stephead"></h4>
  <div id="detail"></div>
  <p class="stack" id="stack"></p>
  <table class="steps"><thead><tr><th class="n">step</th><th>action</th><th>detail</th></tr></thead><tbody id="steps"></tbody></table>
</main>
</div>
<script type="application/json" id="data">|};
      script_json data;
      {|</script>
<script>
|};
      script_text Bundle.bundle;
      {|
</script>
</body>
</html>
|};
    ]
