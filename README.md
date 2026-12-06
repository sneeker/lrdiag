# lrdiag

Finds the syntax errors a [menhir](https://gallium.inria.fr/~fpottier/menhir/) grammar can reach that have no diagnostic and fails CI with the shortest token sequence that reaches each one

It implements §3 of François Pottier, [Reachability and error diagnosis in LR(1) automata](https://cambium.inria.fr/~fpottier/publis/fpottier-reachability-cc2016.pdf), CC 2016  and replays each witness through menhirs own tables

<p align="center">
<img src="meta/derivation.svg" alt="" height="400">
<img src="meta/replay.svg" alt="" height="400">
</p>

In the example configuration grammar a block nests a `list(item)`:

```
item:
  | key = IDENT EQUAL v = value SEMI { Ast.Assign (key, v) }
  | name = IDENT LBRACE body = list(item) RBRACE { Ast.Block (name, body) }
```

The shortest input that leaves the outer block open is `ident lbrace ident lbrace rbrace eof`

On the left is its derivation, built from the edge facts `(s, A, a, z)` the search settled and on the right the same input run through the parser's tables. The parser doesn't stop at `eof` because it first reduces the inner `item`, the empty `list(item)` and then `item list(item)` and only state 03 which waits for the outer `rbrace` and has no action on `eof`

## Grammars

It builds the LALR(1) automaton with `%inline`, parameterised rules and the standard library, precedence declarations, `%on_error_reduce` and menhirs end of stream rule. For every fixture and for the WebAssembly reference grammar its automaton is isomorphic to menhirs, state by state

It rejects anonymous rules and the `let` rule syntax with a line number and for a pager or canonical automaton it needs the `.cmly`. It also rejects grammars that use the `error` token and automata that still have conflicts

## Demo

Adding a `MINUS` token and a `MINUS factor` production to the arith example in the browser and compiling it with `C-c C-c`:

<p align="center"><img src="meta/compiler.gif" alt="" width="860"></p>
