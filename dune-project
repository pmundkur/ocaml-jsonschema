(lang dune 3.17)

(name jsonschema)

(generate_opam_files true)

(license ISC)

(authors "Yuriy Krasilnikov")

(maintainers "Yuriy Krasilnikov")

(source (github YuriyKrasilnikov/ocaml-jsonschema))

(homepage "https://github.com/YuriyKrasilnikov/ocaml-jsonschema")

(bug_reports "https://github.com/YuriyKrasilnikov/ocaml-jsonschema/issues")

(package
 (name jsonschema-core)
 (synopsis "JSON Schema core: $ref resolution, JSON Pointer, instance model")
 (depends
  (ocaml (>= 5.1))
  (yojson (>= 2.0))
  (uri (>= 4.0))
  (ecma-regex (>= 0.1.0))
  (alcotest :with-test)))

(package
 (name jsonschema-validation)
 (synopsis "JSON Schema validation for multiple drafts")
 (depends
  (ocaml (>= 5.1))
  (jsonschema-core (= :version))
  (ipaddr (>= 5.0))
  (domain-name (>= 0.4))
  (ptime (>= 1.0))
  (idna (and (>= 0.4.0) (< 0.5)))
  (alcotest :with-test)))
