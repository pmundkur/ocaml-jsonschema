# Specification Conformance

This document describes the public conformance boundary for this release.

## Specification Scope

The release conformance claim is 100% JSON Schema Core and Validation
conformance for the explicit public draft modules documented below.

JSON Hyper-Schema is a separate specification and is not part of this release's
public conformance claim. The package does not expose a Hyper-Schema API.

## Public API Boundary

The validation package exposes explicit draft modules:

- `Jsonschema_validation.Draft03`
- `Jsonschema_validation.Draft04`
- `Jsonschema_validation.Draft06`
- `Jsonschema_validation.Draft07`
- `Jsonschema_validation.Draft2019_09`
- `Jsonschema_validation.Draft2020_12`

Each module exposes:

- `compile`
- `validate`
- `is_valid`
- `compile_result`
- `evaluate`
- `validate_schema`
- `is_valid_schema`

There is no default draft entrypoint. The package does not expose top-level
`Jsonschema_validation.compile`, `Jsonschema_validation.validate`, or
`Jsonschema_validation.is_valid`; schema-document checks are also exposed only
through explicit draft modules.

## Validation Semantics

The supported public modules implement JSON Schema validation behavior for
their corresponding drafts. Draft-specific behavior is modeled through separate
compiler profiles, keyword sets, identifier rules, reference rules, and format
tables.

Numeric assertions compare JSON integer literals exactly where binary-float
rounding or native-integer conversion would change JSON Schema behavior. The
local numeric exactness runner covers `multipleOf`, inclusive and exclusive
bounds, Draft04 boolean exclusive bounds, and Draft03 legacy `divisibleBy`.

Regular expressions used by `pattern`, `patternProperties`, and `format:
regex` use ECMAScript regular-expression semantics through `ocaml-ecma-regex`.

IDN hostname and IDN email behavior uses `ocaml-idna`.

## Retriever Resource Boundary

The public retriever type is `Uri.t -> Yojson.Safe.t option`. A retriever
supplies an already parsed JSON resource; it does not expose transport
metadata such as HTTP `Content-Type`.

For retrievable JSON Schema resources, media-type enforcement is therefore a
caller/retriever responsibility. The library validates the supplied JSON value
as a JSON Schema resource once it is returned by the retriever.

## Format Assertion Policy

Format assertions are opt-in through `~format_assertion:true`.

Without `~format_assertion:true`, format keywords are compiled without causing
validation failures for invalid format values.

## Result API Boundary

The result API exposes structured validation results and an initial output JSON
projection. Current package tests cover:

- public result API availability on every explicit draft module;
- root metadata annotations;
- upstream annotation corpus files:
  `test/suite/annotations/tests/meta-data.json`, `30/30` executable
  draft-compatible cases;
  `test/suite/annotations/tests/applicators.json`, `40/40` executable
  draft-compatible cases;
  `test/suite/annotations/tests/content.json`, `10/10` executable
  draft-compatible cases;
  `test/suite/annotations/tests/core.json`, `4/4` executable
  draft-compatible cases;
  `test/suite/annotations/tests/format.json`, `6/6` executable
  draft-compatible cases;
  `test/suite/annotations/tests/unevaluated.json`, `29/29` executable
  draft-compatible cases;
  `test/suite/annotations/tests/unknown.json`, `6/6` executable
  draft-compatible cases;
- upstream output content corpus:
  `test/suite/output-tests/draft2019-09/content`, `4/4` executable
  `basic` output cases;
  `test/suite/output-tests/draft2020-12/content`, `4/4` executable
  `basic` output cases;
- local output structure runner:
  Draft2019-09 `flag` / `basic` / `detailed` / `verbose`, `48/48` executable
  structure and exact expansion cases;
  Draft2020-12 `flag` / `basic` / `detailed` / `verbose`, `49/49` executable
  structure and exact expansion cases;
- targeted metaschema/dialect runner:
  `29/29` executable cases covering root `$schema` dialect selection, unknown
  `$schema` URI fallback to the explicit public entrypoint dialect, ordinary
  subschemas not switching dialect from `$schema` alone, `validate_schema`
  checks for `$schema` string URI, URI scheme, URI normalization,
  ordinary-subschema placement, embedded-resource placement, validation against
  known and retriever-provided metaschemas, unresolved-metaschema reporting,
  required/optional/no-validation vocabulary behavior,
  explicit entrypoint metaschema validation for schemas without `$schema`,
  exact bundled public draft metaschema retrieval,
  official recursive metaschema validation for `definitions` / `$defs`, local
  Draft2020-12 vocabulary metaschema resolution,
  Draft2019-09 tuple-item `$id` indexing under a Draft2020-12 root, and
  Draft2020-12 `$dynamicAnchor` registration under a Draft2019-09 root;
- Draft2020-12 basic output for a root `readOnly` annotation;
- dropping annotations when the enclosing validation fails.

The annotation-suite runner is complete for the current upstream annotation
corpus. The output content runner is complete for the current upstream
Draft2019-09 and Draft2020-12 `basic` content fixtures. The local output
structure runner covers the current `flag`, `basic`, `detailed`, `verbose`,
`anyOf`, `oneOf`, `not`, selected `then`/`else` branch errors, unresolved and
resolved `$ref` locations, Draft2019-09 `$recursiveRef`, Draft2020-12
`$dynamicRef`, absolute error locations, valid annotation output cases,
detailed array/object applicator hierarchy, and verbose logic,
applicator/reference/conditional hierarchy cases. The current verbose local
slice includes `anyOf`, zero-match `oneOf`, multi-match `oneOf`, `not`,
`items`, `prefixItems`, `contains`, `unevaluatedItems`, `patternProperties`,
explicit `minContains` / `maxContains` modifier keyword units,
Draft2019-09 `additionalItems`, compatibility `dependencies`,
`dependentSchemas`, `propertyNames`, `unevaluatedProperties`, direct assertion
keyword units, resolved `$ref`, Draft2019-09 `$recursiveRef`, and Draft2020-12
`$dynamicRef`.
