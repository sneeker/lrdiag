let css =
  {|.plates { --ink: #111; --soft: #8c8c8c; --blue: #6c70f0; --pale: #c9cafa; --coral: #f2706c; font-family: var(--serif); color: var(--ink); }
.plates figure { margin: 0; }
.plates svg a { text-decoration: none; }
.plates sup { font-size: 0.72em; }
.plates .row { display: grid; grid-template-columns: repeat(auto-fit, minmax(22em, 1fr)); gap: 2.5em 3em; align-items: start; margin: 2.2em 0 0; }
.plates .fig { text-align: center; cursor: pointer; }
.plates .fig svg { max-width: 100%; height: auto; }
.plates .cap { margin-top: 0.5em; text-align: center; font-size: 0.92em; line-height: 1.5; }
.plates .cap .l { display: block; }
.plates .cap .dim { color: #555; }
.plates .tt { font-family: var(--mono); font-size: 0.86em; text-transform: lowercase; }
.plates .nt { font-style: italic; }
.plates .bar { display: flex; flex-wrap: wrap; gap: 0.4em 1.4em; align-items: baseline; justify-content: center; margin: 1.6em 0 0; }
.plates select { font: inherit; font-size: 0.95em; border: 0; border-bottom: 0.5px solid #000; background: none; padding: 0 0.2em; }
.plates .hint { color: var(--soft); font-size: 0.85em; }
.plates .node text, .plates .edge text { transition: fill 0.35s ease; }
.plates .node ellipse, .plates .node polygon, .plates .edge path, .plates .edge polygon { transition: stroke 0.35s ease, fill 0.35s ease, stroke-width 0.35s ease, opacity 0.35s ease; }
.plates .future ellipse { stroke: #a5a5a5; stroke-dasharray: 2 1.6; }
.plates .future text { fill: #a5a5a5; }
.plates .edge.future path { stroke: #b5b5b5; stroke-dasharray: 2.4 1.8; }
.plates .edge.future polygon { stroke: #b5b5b5; fill: #b5b5b5; }
.plates .node.cur ellipse { stroke: var(--blue); fill: var(--pale); }
.plates .edge.path path { stroke: var(--blue); }
.plates .edge.path polygon { stroke: var(--blue); fill: var(--blue); }
.plates .edge.error path, .plates .edge.exhausted path, .plates .edge.accept path { display: none; }
.plates .edge.error.sel polygon { stroke: var(--coral); fill: var(--coral); }
.plates .edge.error polygon { stroke: #b5b5b5; fill: #b5b5b5; }
.plates .edge.error.sel text { fill: #e0524d; }
.plates g#err ellipse, .plates g#out ellipse, .plates g#acc ellipse { display: none; }
.plates .node.errstate ellipse { stroke: var(--coral); }
.plates .node.errstate.on ellipse { fill: #fbd3d1; }
.plates .node.on ellipse { fill: #ffffff; }
.plates .node.front ellipse { fill: var(--pale); stroke: var(--blue); }
.plates .node.errstate.front ellipse { fill: #f7a19e; stroke: var(--coral); }
.plates .node.errstate.picked ellipse { stroke-width: 1.8; }
.plates .node.dist text { fill: #8c8c8c; }
.plates .node.dist.front text { fill: var(--blue); }
.plates .node.dist.future text { fill: #d0d0d0; }
.plates .node.leaf ellipse { fill: #ffffff; }
.plates .node.lookahead ellipse { stroke-dasharray: 2 1.6; }
.plates .node.eps ellipse { stroke: #a5a5a5; }
.plates .edge.used path { stroke: var(--blue); }
.plates .edge.used polygon { stroke: var(--blue); fill: var(--blue); }
.plates .edge.goal path { stroke: var(--soft); }
.plates .edge.goal polygon { stroke: var(--soft); fill: var(--soft); }
.plates .edge.goal.on path { stroke: var(--coral); }
.plates .edge.goal.on polygon { stroke: var(--coral); fill: var(--coral); }
.plates .node.root ellipse, .plates .node.goal ellipse { stroke-width: 1.2; }
.plates .blob { stroke-dasharray: 3 2.2; stroke-width: 0.8; fill-opacity: 0; stroke-opacity: 0; transition: fill-opacity 0.45s ease, stroke-opacity 0.45s ease; }
.plates .blob.on { fill-opacity: 0.32; stroke-opacity: 0.75; }
.plates .blob.hot { fill-opacity: 0.55; stroke-opacity: 1; }
.plates .paused .fig { cursor: pointer; }
.plates-card { position: fixed; z-index: 10; pointer-events: none; background: #fff; border: 0.5px solid #000; padding: 0.45em 0.75em; font: 15px/1.5 var(--serif); max-width: 34em; display: none; box-shadow: 0 1px 6px rgba(0, 0, 0, 0.08); }
.plates-card .h { font-variant: small-caps; letter-spacing: 0.04em; }
.plates-card .tt { font-family: var(--mono); font-size: 0.86em; }
.plates-card .nt { font-style: italic; }
.plates-card .dim { color: #8c8c8c; }
@media (prefers-reduced-motion: reduce) { .plates * { transition: none !important; } }
|}
