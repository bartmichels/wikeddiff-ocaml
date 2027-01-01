# wikeddiff-ocaml

An OCaml reimplementation of
[wikEdDiff](https://en.wikipedia.org/wiki/User:Cacycle/diff) 1.2.4 by Cacycle. It compares two
documents and reports where they differ, with moved-block detection. No user interface, no
dependencies.

`Diff_engine.Engine.compare` takes a `Diff_engine.Diff_settings.t` and the two versions and
returns a `Diff_engine.Comparison.t` — a stream of fragments, each marked as unchanged, inserted,
deleted, a moved block, a mark left behind by one, or an elision. Presentation is the caller's.

`Diff_engine.Diff_html.render` is the reference renderer: it turns a comparison into the same
markup the original JavaScript emits, which is what the oracle below checks.

## Validation

Every lexer and the whole engine are checked against the original JavaScript. `test/oracle` runs
Cacycle's `wikeddiff.js` under Node to record expected output for 436 lexer cases and 456 full
comparisons; `dune runtest` replays those fixtures against the OCaml.
