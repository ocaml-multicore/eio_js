(lang dune 3.9)
(name eio_js_backend)
(generate_opam_files true)
(source (github ocaml-multicore/eio_js))
(license ISC)
(authors "Jérôme Vouillon")
(maintainers "jerome@tarides.com")
(documentation "https://ocaml-multicore.github.io/eio_js/")
(package
 (name eio_js_backend)
 (synopsis "Simple Eio scheduler for JavaScript environments")
 (description "An Eio scheduler suitable for JavaScript environments.")
 (depends
  (mdx (and (>= 2.4.1) :with-test))
  (eio (>= 1.4))))
(package
 (name eio_brr)
 (synopsis "Eio support for Brr")
 (description "This package provides Eio variants of Brr functions, which return directly instead of returning a future.")
 (depends
  (eio_js_backend (= :version))
  (brr (>= 0.0.9))
  (js_of_ocaml-compiler (and (>= 6.4.0) :with-test))))
(package
 (name js_of_ocaml-eio)
 (synopsis "Eio-based JavaScript bindings")
 (description "An Eio counterpart to package js_of_ocaml-lwt.")
 (depends
  (eio_js_backend (= :version))
  (js_of_ocaml-ppx (>= "6.4.0"))
  (js_of_ocaml (>= 6.4.0))))
(using mdx 0.2)
