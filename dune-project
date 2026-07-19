(lang dune 3.22)

(name opam-repo-seeing-eye)

(generate_opam_files true)

(source
 (github shonfeder/opam-repo-seeing-eye))

(authors "Shon Feder <shon.feder@gmail.com>")

(maintainers "Shon Feder <shon.feder@gmail.com>")

(license MIT)

(package
 (name opam-repo-seeing-eye)
 (synopsis "An assemblage of utilities to oversee the opam repo CI")
 (description "
Just some hacks to help expedite triage of results at the moment. The current
status of this is rough, idiosyncratic utility for pragmatic personal use.
")
 (depends
  ocaml
  lambdasoup
  ezcurl
  bos
  kwdcmd
  uri
  re
  (cmdliner
   (>= 2.0.0))))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
