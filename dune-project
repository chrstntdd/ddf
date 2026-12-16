(lang dune 3.15)

(using mdx 0.4)

(name ddf)

(generate_opam_files true)

(source
 (github chrstntdd/ddf))

(authors "Christian Todd")

(maintainers "Christian Todd")

(license MIT)

(documentation https://url/to/documentation)

(package
 (name ddf)
 (synopsis "discard directories fast")
 (description
  "cli to `mv` directories and files to a graveyard for quick cleanup and undo")
 (depends
  (ocaml (>= 5.1))
  sqlite3
  (cmdliner (>= 2.0.0))
  (alcotest :with-test)
  (qcheck-alcotest (and :with-test (>= 0.91)))
  (mdx (and :with-test (>= 2.3)))))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/dune-files.html#dune-project
