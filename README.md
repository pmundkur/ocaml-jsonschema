# ocaml-jsonschema

JSON Schema validation for OCaml.

The library compiles JSON Schema documents into reusable validators. Draft
semantics are selected explicitly through draft-specific modules; there is no
implicit default draft API.

## Packages

- **jsonschema-core**: JSON Pointer, instance model, schema registry, `$ref`
  resolution, and the ECMAScript regular-expression adapter.
- **jsonschema-validation**: validation keywords and format validators for the
  supported JSON Schema drafts.

## Supported Drafts

Use one of these modules explicitly:

- `Jsonschema_validation.Draft03`
- `Jsonschema_validation.Draft04`
- `Jsonschema_validation.Draft06`
- `Jsonschema_validation.Draft07`
- `Jsonschema_validation.Draft2019_09`
- `Jsonschema_validation.Draft2020_12`

Each module exposes the same operations:

- `compile`: compile a schema into a reusable validator;
- `validate`: validate one JSON value with a compiled validator;
- `is_valid`: return `true` when validation produces no errors;
- `validate_schema`: validate local schema-document requirements such as
  `$schema` URI shape and placement;
- `is_valid_schema`: return `true` when schema-document validation produces no
  errors.

There is intentionally no top-level `Jsonschema_validation.compile`,
`validate`, `is_valid`, `validate_schema`, or `is_valid_schema`: choosing a
draft changes observable behavior.

## Conformance Scope

This release's public conformance claim is 100% JSON Schema Core and Validation
conformance for the public draft modules listed above. Within that scoped
boundary, the package is backed by the validation corpus, annotation corpus,
output gates, metaschema/dialect gates, and local requirement-ledger evidence
listed below.

JSON Hyper-Schema is not part of this release's public conformance claim. The
package does not expose a Hyper-Schema API.

## Installation

For local development:

```sh
opam install . --deps-only --with-test
dune build
dune runtest
```

## Usage

```ocaml
let schema =
  Yojson.Safe.from_string
    {|{
      "type": "object",
      "properties": {
        "name": { "type": "string" },
        "age": { "type": "integer", "minimum": 0 }
      },
      "required": ["name"]
    }|}

module Draft = Jsonschema_validation.Draft2020_12

let validator = Draft.compile schema

let () =
  let data = Yojson.Safe.from_string {|{"name": "Alice", "age": 30}|} in
  match Draft.validate validator data with
  | [] -> print_endline "valid"
  | errors ->
      List.iter
        (fun error -> print_endline (Jsonschema_core.Error.to_string error))
        errors
```

Format assertions are opt-in through `~format_assertion:true`:

```ocaml
let validator = Draft.compile ~format_assertion:true schema
```

## Validation Coverage

The local validation runners cover the JSON-Schema-Test-Suite validation corpus
for the public draft modules:

| Draft | Mandatory | Optional | Format | Total |
|---|---:|---:|---:|---:|
| Draft03 | 434/434 | 22/22 | 95/95 | 551/551 |
| Draft04 | 615/615 | 100/100 | 201/201 | 916/916 |
| Draft06 | 834/834 | 106/106 | 268/268 | 1208/1208 |
| Draft07 | 922/922 | 118/118 | 535/535 | 1575/1575 |
| Draft2019-09 | 1250/1250 | 158/158 | 600/600 | 2008/2008 |
| Draft2020-12 | 1290/1290 | 162/162 | 608/608 | 2060/2060 |

Total validation corpus coverage for the public draft modules: `8318/8318`.

Numeric exactness is covered by a local runner outside the corpus total. It
checks large JSON integer literals for `multipleOf`, inclusive and exclusive
numeric bounds, Draft04 boolean exclusive bounds, and Draft03 legacy
`divisibleBy`: `7/7` executable local Alcotest cases covering `8/8`
exactness assertions.

Metaschema and dialect-resource coverage is tracked separately from the
validation corpus. The targeted metaschema runner covers root `$schema`
dialect selection, unknown `$schema` URI fallback to the explicit public
entrypoint dialect, ordinary subschemas not switching dialect from `$schema`
alone, explicit `validate_schema` checks for `$schema` URI string, scheme,
normalization, ordinary-subschema placement, schema validation against known
and retriever-provided metaschemas, unresolved-metaschema reporting, and
embedded schema resources that switch dialect through `$schema`. It also
covers required, optional, and no-validation vocabulary behavior. Known
metaschemas are bundled from the official JSON Schema resources, schemas
without `$schema` validate against the explicit public entrypoint metaschema,
and Draft2020-12 vocabulary metaschema resources resolve locally without
network or test fixtures.
Draft2020-12 roots can index Draft2019-09 tuple-item `$id` declarations, and
Draft2019-09 roots can resolve Draft2020-12 `$dynamicAnchor` / `$dynamicRef`
resources.
Retriever callbacks supply already parsed JSON resources. Media-type checks
for remotely fetched schema or metaschema resources, such as HTTP
`Content-Type`, are the caller/retriever responsibility before returning a JSON
value to the library.

The public draft modules also expose an initial result API through
`compile_result` and `evaluate`. The current result gate covers root metadata
annotations, applicator annotation propagation, content annotations,
core reference annotation propagation, format annotations, unevaluated
annotation propagation, unknown keyword annotations, basic output JSON, and
failed-validation annotation dropping. The annotation corpus runner covers all
current upstream annotation files. The Draft2019-09 and Draft2020-12 output
content corpus runner covers the current upstream `basic` content output
fixtures. A local output structure runner covers `flag`, `basic`, `detailed`,
`verbose`, `anyOf` and `oneOf` context, `not`, selected `then`/`else`
branch errors, unresolved and resolved `$ref` locations, absolute keyword
locations for errors, Draft2019-09 `$recursiveRef`, Draft2020-12
`$dynamicRef`, valid annotation output, detailed array/object applicator
hierarchy, and verbose logic/applicator/reference/conditional hierarchy cases
for Draft2019-09 and Draft2020-12. The verbose hierarchy slice covers
`anyOf`, zero-match `oneOf`, multi-match `oneOf`, `not`, `items`,
`prefixItems`, `contains`, `unevaluatedItems`, `patternProperties`,
explicit `minContains` / `maxContains` modifier keyword units,
Draft2019-09 `additionalItems`, compatibility `dependencies`,
`dependentSchemas`, `propertyNames`, `unevaluatedProperties`, direct assertion
keyword units, resolved `$ref`, Draft2019-09 `$recursiveRef`, and Draft2020-12
`$dynamicRef` local cases. Output structure coverage is separate from the
`8318/8318` validation-corpus number.

Annotation corpus coverage:

- `test/suite/annotations/tests/meta-data.json`: `30/30` executable
  draft-compatible cases.
- `test/suite/annotations/tests/applicators.json`: `40/40` executable
  draft-compatible cases.
- `test/suite/annotations/tests/content.json`: `10/10` executable
  draft-compatible cases.
- `test/suite/annotations/tests/core.json`: `4/4` executable
  draft-compatible cases.
- `test/suite/annotations/tests/format.json`: `6/6` executable
  draft-compatible cases.
- `test/suite/annotations/tests/unevaluated.json`: `29/29` executable
  draft-compatible cases.
- `test/suite/annotations/tests/unknown.json`: `6/6` executable
  draft-compatible cases.

Output content corpus coverage:

- `test/suite/output-tests/draft2019-09/content`: `4/4` executable
  `basic` output cases.
- `test/suite/output-tests/draft2020-12/content`: `4/4` executable
  `basic` output cases.

Output structure local coverage:

- Draft2019-09 `flag` / `basic` / `detailed` / `verbose`: `48/48`
  executable local structure and exact expansion cases.
- Draft2020-12 `flag` / `basic` / `detailed` / `verbose`: `49/49`
  executable local structure and exact expansion cases.

Stable evidence documents:

- [NORMATIVE_HIERARCHY.md](NORMATIVE_HIERARCHY.md)
- [SPEC_CONFORMANCE.md](SPEC_CONFORMANCE.md)
- [NORMATIVE_TEST_MATRIX.md](NORMATIVE_TEST_MATRIX.md)
- [TEST_EVIDENCE_AUDIT.md](TEST_EVIDENCE_AUDIT.md)
- [DEVIATION_REGISTER.md](DEVIATION_REGISTER.md)

## Regex And Format Semantics

JSON Schema regular expressions use ECMAScript semantics through
`ocaml-ecma-regex`.

IDN hostname and IDN email validation use `ocaml-idna`. URI, IRI, URI template,
date/time, email, IP address, JSON Pointer, Relative JSON Pointer, duration,
UUID, and regex formats are wired through draft-aware format tables.

## License

ISC
