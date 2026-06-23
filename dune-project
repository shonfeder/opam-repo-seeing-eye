(lang dune 3.22)

(name opam-repo-ci-diff)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name opam-repo-ci-diff)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends
  ocaml
  lambdasoup
  ezcurl
  bos
  kwdcmd
  uri
  re
  (cmdliner
   (>= 2.0.0)))
 (tags
  ("add topics" "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
