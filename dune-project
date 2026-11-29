(lang dune 3.16)

(name cocyrus)

(generate_opam_files true)

(source
 (github cyrus-/cocyrus))

(license MIT)

(authors "Cyrus Omar")

(maintainers "Cyrus Omar <cyology@gmail.com>")

(package
 (name cocyrus)
 (synopsis "An OCaml / js_of_ocaml outliner for daily dashboards, pomodoros, and tasks")
 (depends
  (ocaml (>= 5.1))
  (dune (>= 3.16))
  js_of_ocaml
  js_of_ocaml-ppx
  yojson
  (alcotest :with-test)))
