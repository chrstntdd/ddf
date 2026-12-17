(lang dune 3.25)

(using mdx 0.6)

(name ddf)

(generate_opam_files true)

(source
 (github chrstntdd/ddf))

(authors "Christian Todd")

(maintainers "Christian Todd")

(license MIT)

(package
 (name ddf)
 (synopsis "Discard directories fast")
 (description
  "cli to `mv` directories and files to a graveyard for quick cleanup and undo")
 (depends
  (ocaml (>= 5.5))
  (sqlite3 (>= 5.4))
  (cmdliner (>= 2.1))
  (alcotest (and :with-test (>= 1.10)))
  (qcheck-core (and :with-test (>= 0.91)))
  (qcheck-alcotest (and :with-test (>= 0.91)))
  (mdx (and :with-test (>= 2.7)))
  (ocamlformat (and :with-dev-setup (= 0.30.0)))
  (ocaml-lsp-server :with-dev-setup)
  (utop :with-dev-setup)))
