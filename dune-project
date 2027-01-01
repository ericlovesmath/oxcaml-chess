(lang dune 3.19)

(name oxcaml-chess)

(generate_opam_files true)

(source
 (github ericlovesmath/oxcaml-chess))

(authors "Eric Lee")

(maintainers "Eric Lee")

(license MIT)

(package
 (name oxcaml-chess)
 (synopsis "A chess engine written in OxCaml")
 (description
  "A chess engine built on OxCaml's unboxed types and mode system")
 (depends
  (ocaml (>= 5.4))
  core
  ox
  unboxed_datatypes
  ppx_jane
  ppx_for_loop
  ppx_with
  ppx_ox
  expectable
  expect_test_helpers_core
  core_unix
  time_now
  core_bench))
