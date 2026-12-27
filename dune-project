(lang dune 3.20)

(using directory-targets 0.1)

(name rostfri)

(generate_opam_files)

(package
 (name rostfri)
 (synopsis "The Rostfri language: a parser, a formatter, a type checker and an interpreter")
 (depends
  (ocaml
   (>= 5.3))
  zarith))
