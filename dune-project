(lang dune 3.20)

(name nerd_invokation)

(generate_opam_files true)

(source
 (github piovium/nerd-invokation))

(license AGPL-3.0-or-later)

(authors "Piovium Labs")

(maintainers "Piovium Labs")

(package
 (name nerd_invokation)
 (synopsis "OCaml rewrite of Genius Invokation TCG simulator (upstream: piovium/genius-invokation)")
 (description "OCaml implementation of the Genius Invokation TCG simulator core, typings, utils, Wasm and C FFI targets.")
 (depends
  (ocaml (>= 5.5.0))
  containers
  yojson
  ppx_deriving
  ppx_deriving_yojson
  ppx_expect
  ocaml-protoc-plugin
  js_of_ocaml
  js_of_ocaml-ppx
  wasm_of_ocaml-compiler
  (alcotest :with-test)
  (qcheck-alcotest :with-test)))
