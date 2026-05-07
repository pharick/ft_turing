(lang dune 3.22)

(name ft_turing)

(generate_opam_files true)

(authors "Artem Forkunov <artemforkunov@gmail.com>")

(maintainers "Artem Forkunov <artemforkunov@gmail.com>")

(homepage "https://github.com/pharick/ft_turing")

(bug_reports "https://github.com/pharick/ft_turing/issues")

(license MIT)

(package
 (name ft_turing)
 (synopsis "A Turing machine simulator")
 (description
  "A Turing machine simulator written in OCaml. It allows you to define your own Turing machines and run them to see how they work.")
 (depends
  (alcotest :with-test)
  (ocaml-lsp-server :with-dev-setup)
  (ocamlformat :with-dev-setup)
  (odoc :with-doc)
  (utop :with-dev-setup)
  ocaml
  yojson))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
