(lang dune 3.5)
(name mldoc)
(generate_opam_files true)
(license AGPL-3.0-only)
(authors "tiensonqin <tiensonqin@gmail.com>" "RCmerci <rcmerci@gmail.com>")
(maintainers "logseq team")
(source (github logseq/mldoc))

(package
 (name mldoc)
 (synopsis "Another Org-mode and Markdown parser implemented using OCaml and Angstrom")
 (description "Another Org-mode and Markdown parser implemented using OCaml and Angstrom.")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (angstrom (= dev))
  bigstringaf
  ppx_deriving_yojson
  uri
  yojson
  (xmlm (= dev))
  (alcotest :with-test)
  (qcheck :with-test)
  (qcheck-alcotest :with-test)))

(package
 (name mldoc-cli)
 (synopsis "Native command-line converter for Mldoc")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (mldoc (= :version))
  (cmdliner (>= 1.1.0))
  lwt))

(package
 (name mldoc-js)
 (synopsis "JavaScript export of Mldoc")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (mldoc (= :version))
  (js_of_ocaml (= 6.5.0))
  (js_of_ocaml-compiler (= 6.5.0))
  (js_of_ocaml-ppx (and :build (= 6.5.0)))))

(package
 (name mldoc-bench)
 (synopsis "Benchmark and timing tools for Mldoc")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (mldoc (= :version))
  core
  core_bench
  core_unix))
