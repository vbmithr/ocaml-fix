(lang dune 3.17)

(name fixprotocol)

(formatting disabled)

(generate_opam_files true)

(source
 (github vbmithr/ocaml-fix))

(authors "Vincent Bernardoff <vbmithr@gmail.com>")

(maintainers "Vincent Bernardoff <vbmithr@gmail.com>")

(license ISC)

(documentation https://github.com/vbmithr/ocaml-fix)

(package
 (name fixtypes)
 (synopsis "FIX protocol: the standard field types")
 (description
  "The enumerations and value types of the Financial Information eXchange (FIX) protocol (side, order type, time in force, security type, dates and times, and so on), each with its wire encoding, sexp and JSON codecs.")
 (depends
  (ocaml
   (>= 4.14))
  dune
  core
  ppx_jane
  ppx_deriving
  ppx_yojson_conv
  json-data-encoding
  fmt
  uuidm
  rresult
  astring
  ptime
  sexplib
  tyre
  (ppx_sexp_conv :with-test)
  (alcotest :with-test)))

(package
 (name fixprotocol)
 (synopsis "FIX protocol: create, parse and serialize fields and messages")
 (description
  "Builds FIX fields and messages from the standard tags, parses them from a stream with angstrom and serializes them with faraday.")
 (depends
  (ocaml
   (>= 4.14))
  dune
  fixtypes
  ppx_sexp_conv
  ppx_yojson_conv
  ppx_bin_prot
  rresult
  astring
  ptime
  sexplib
  angstrom
  faraday))

(package
 (name fix-async)
 (synopsis "FIX protocol: a client session over Async")
 (description
  "Reads and writes FIX messages on an Async reader and writer.")
 (depends
  (ocaml
   (>= 4.14))
  dune
  fixprotocol
  ppx_sexp_conv
  ppx_bin_prot
  core
  async
  logs
  logs-async
  angstrom-async
  faraday-async
  async-uri))
