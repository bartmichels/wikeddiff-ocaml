(lang dune 3.20)
(implicit_transitive_deps false)
(generate_opam_files true)
(name wikeddiff)
(license MIT)
(authors bartmichels)
(maintainers bartmichels)
(source
 (github bartmichels/wikeddiff-ocaml))

(package
 (name wikeddiff)
 (synopsis "An OCaml reimplementation of the wikEdDiff text comparison engine")
 (depends
  (ocaml
   (>= 5.2))
  (alcotest :with-test)))
