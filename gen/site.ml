let read f = In_channel.with_open_bin f In_channel.input_all

let script = Lrdiag.Html.script_text

let () =
  let compiler = read Sys.argv.(1) and viz = read Sys.argv.(2) in
  let examples =
    List.map
      (fun f -> (Filename.remove_extension (Filename.basename f), read f))
      (Array.to_list (Array.sub Sys.argv 3 (Array.length Sys.argv - 3)))
  in
  let examples = `List (List.map (fun (n, t) -> `List [ `String n; `String t ]) examples) in
  print_string
    (String.concat ""
       [
         {|<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>LR(1) error diagnosis</title>
<style>
|};
         Lrdiag.Html.fonts;
         Lrdiag.Html.code;
         {|:root { --code: "JetBrains Mono", "Libertinus Mono", monospace;  --serif: "Libertinus Serif", "Linux Libertine O", Georgia, serif; --mono: "Libertinus Mono", "Courier New", monospace; --rule: #d9d9d4; --soft: #8c8c8c; }
* { box-sizing: border-box; }
html { background: #fff; }
body { margin: 0; color: #111; background: #fff; font: 17px/1.45 var(--serif); font-kerning: normal; }
#wrapper { max-width: 74em; margin: 0 auto; padding: 2em 2.2em 5em; }
select { font: inherit; color: inherit; border: 0; background: none; padding: 0; margin: 0; appearance: none; -moz-appearance: none; cursor: pointer; }
select:hover, #go:hover { color: #3f45d8; }
button:focus-visible, select:focus-visible, textarea:focus-visible { outline: 1px dotted #000; outline-offset: 2px; }
.buffer { font: 500 13px/1.7 var(--code); color: #1a1a1a; font-variant-ligatures: none; -webkit-font-smoothing: antialiased; }
.editor { position: relative; display: grid; grid-template-columns: 3.4em minmax(0, 1fr); overflow: hidden; resize: vertical; min-height: 6em; }
.gutter { margin: 0; padding: 0.5em 1em 0.5em 0; text-align: right; color: #b8b8b2; font: inherit; overflow: hidden; user-select: none; white-space: pre; }
.gutter .cur { color: #555; }
.code { position: relative; overflow: hidden; }
.hlline { position: absolute; left: 0; right: 0; height: 1.7em; background: #f2f2ec; pointer-events: none; }
.code pre, .code textarea { margin: 0; border: 0; padding: 0.5em 0.4em; font: inherit; white-space: pre; tab-size: 2; position: absolute; inset: 0; overflow: auto; }
.code pre { pointer-events: none; color: #111; overflow: hidden; }
.code textarea { resize: none; outline: none; background: transparent; color: transparent; caret-color: #111; }
.code textarea::selection { background: rgba(108, 112, 240, 0.2); color: transparent; }
.modeline { display: flex; align-items: baseline; gap: 0 1.6em; background: #ebebe5; color: #333; font: 500 12px/2 var(--code); padding: 0 0.9em; white-space: nowrap; overflow: hidden; }
.modeline .buf select, .modeline .buf { color: #111; }
.modeline select { font-family: var(--code); font-weight: 500; }
.modeline .dim { color: #888; }
.spacer { flex: 1; }
#go { font: inherit; color: #555; background: none; border: 0; padding: 0; cursor: pointer; }
#go kbd { font: inherit; color: #3f45d8; }
.minibuffer { font: 500 12px/2 var(--code); color: #666; padding: 0 0.9em; min-height: 1.9em; white-space: pre-wrap; }
.minibuffer.bad { color: #d4433e; }
.hl-d { color: #9a55c0; }
.hl-t { color: #3f45d8; }
.hl-n { color: #111; }
.hl-ty { color: #c47f12; }
.hl-a { color: #9c9c96; }
.hl-c { color: #9c9c96; font-style: italic; }
.hl-p { color: #e0524d; }
.hl-x { color: #62b266; }
#out { margin-top: 1.2em; }
|};
         Lrdiag.Plates.css;
         {|</style>
</head>
<body>
<div id="wrapper">
<div class="buffer">
<div class="editor"><pre class="gutter" id="gutter"></pre><div class="code"><div class="hlline" id="hlline"></div><pre id="hl" aria-hidden="true"></pre><textarea id="src" spellcheck="false" autocapitalize="off" autocomplete="off" aria-label="menhir grammar"></textarea></div></div>
<div class="modeline"><span id="flag">-:---</span><span class="buf"><select id="example" aria-label="example"></select>.mly</span><span id="pos" class="dim">All L1</span><span>(Menhir <span class="dim">entry</span> <select id="entry" aria-label="entry"></select>)</span><span class="spacer"></span><button id="go"><kbd>C-c C-c</kbd> compile</button></div>
<div class="minibuffer" id="status"></div>
</div>
<div id="out"></div>
</div>
<script type="application/json" id="examples">|};
         Lrdiag.Html.script_json examples;
         {|</script>
<script>
|};
         script viz;
         {|
</script>
<script>
|};
         script compiler;
         {|
</script>
</body>
</html>
|};
       ])
