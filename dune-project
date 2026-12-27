(lang dune 3.24)


(name rostfri)

(generate_opam_files)

(package
 (name rostfri)
 (synopsis "The Rostfri language: a parser, a formatter, a type checker and an interpreter")
 (depends
  (ocaml
   (>= 5.5))
  zarith))
