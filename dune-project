(lang dune 3.24)


(name semla)

(generate_opam_files)

(package
 (name semla)
 (synopsis "The Semla language: a parser, a formatter, a type checker and an interpreter")
 (depends
  (ocaml
   (>= 5.5))
  zarith))
