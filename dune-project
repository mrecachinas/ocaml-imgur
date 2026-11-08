(lang dune 3.0)

(name imgur)

(generate_opam_files true)

(source
 (github mrecachinas/ocaml-imgur))

(authors "Michael Recachinas <m.recachinas@gmail.com>")

(maintainers "Michael Recachinas <m.recachinas@gmail.com>")

(license BSD-3-Clause)

(package
 (name imgur)
 (synopsis "OCaml bindings for the Imgur API")
 (description "OCaml bindings for Imgur's REST API v3")
 (depends
  (ocaml
   (>= 4.14))
  (lwt
   (>= 5.3))
  (cohttp-lwt-unix
   (>= 5.0))
  tls-lwt
  (yojson
   (>= 2.0))
  (uri
   (>= 4.0))
  (ppx_yojson_conv
   (>= v0.15))
  (ppx_yojson_conv_lib
   (>= v0.15))
  (alcotest :with-test)
  (alcotest-lwt :with-test)))
