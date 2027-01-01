# wikeddiff-ocaml

An OCaml reimplementation of
[wikEdDiff](https://en.wikipedia.org/wiki/User:Cacycle/diff) 1.2.4 by Cacycle. It compares two
documents and returns a redline as HTML, with moved-block detection. No user interface, no
dependencies.

`Diff_engine.Engine.diff_html` takes a `Diff_engine.Diff_settings.t` and the two versions, and
returns the markup.

## Validation

Every lexer and the whole engine are checked against the original JavaScript. `test/oracle` runs
Cacycle's `wikeddiff.js` under Node to record expected output for 436 lexer cases and 456 full
comparisons; `dune runtest` replays those fixtures against the OCaml.
