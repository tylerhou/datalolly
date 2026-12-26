(lang dune 3.24)

(using menhir 3.0)

(name datalolly)

(generate_opam_files true)

(source
 (github tylerhou/datalolly))

(authors "Tyler Hou <thou@princeton.edu>")

; (documentation https://url/to/documentation)

(package
 (name datalolly)
 (depends ocaml core core_kernel core_unix ppx_jane))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
