# Test Evidence Audit

This document lists the release-facing evidence gates for the current public
API boundary.

## Package Gates

Run:

```sh
opam exec -- dune runtest
opam exec -- dune build @install
```

Expected result:

- all package tests pass;
- install build completes.

## Numeric Exactness Gate

Runner:

```sh
opam exec -- dune exec ./test/test_numeric_exactness.exe
```

Expected result:

- large JSON integer literals are compared exactly for `multipleOf`;
- inclusive and exclusive numeric bounds do not collapse through binary-float
  rounding;
- Draft04 boolean exclusive bounds use the same exact integer comparison path;
- Draft03 legacy `divisibleBy` uses exact integer modulo when both operands are
  JSON integer literals;
- `7/7` executable local Alcotest cases pass, covering `8/8` exactness
  assertions.

## Public Draft Smoke Gate

Runner:

```sh
opam exec -- dune exec ./test/test_draft_layers.exe
```

Expected public modules:

- `Draft03`
- `Draft04`
- `Draft06`
- `Draft07`
- `Draft2019_09`
- `Draft2020_12`

Expected result: all six modules compile and validate a basic schema.

## Result And Output Smoke Gate

Runner:

```sh
opam exec -- dune exec ./test/test_result_output_api.exe
```

Expected result:

- all six explicit draft modules expose `compile_result` and `evaluate`;
- root metadata annotations are observable;
- Draft2020-12 basic output exposes a root `readOnly` annotation;
- failed validation does not expose annotations.

## Annotation Corpus Gate

Runner:

```sh
opam exec -- dune exec ./test/test_annotations_suite.exe
```

Expected result:

- `test/suite/annotations/tests/meta-data.json` is parsed directly;
- `test/suite/annotations/tests/applicators.json` is parsed directly;
- `test/suite/annotations/tests/content.json` is parsed directly;
- `test/suite/annotations/tests/core.json` is parsed directly;
- `test/suite/annotations/tests/format.json` is parsed directly;
- `test/suite/annotations/tests/unevaluated.json` is parsed directly;
- `test/suite/annotations/tests/unknown.json` is parsed directly;
- compatibility filtering is applied per public draft module;
- `30/30` draft-compatible executable metadata annotation cases pass.
- `40/40` draft-compatible executable applicator annotation cases pass.
- `10/10` draft-compatible executable content annotation cases pass.
- `4/4` draft-compatible executable core annotation cases pass.
- `6/6` draft-compatible executable format annotation cases pass.
- `29/29` draft-compatible executable unevaluated annotation cases pass.
- `6/6` draft-compatible executable unknown keyword annotation cases pass.

## Metaschema And Dialect Resource Gate

Runner:

```sh
opam exec -- dune exec ./test/test_metaschema_vocabulary_exactness.exe
```

Expected result:

- a root `$schema` URI selects a known JSON Schema draft dialect for validation
  behavior;
- an unknown `$schema` URI keeps the explicit public entrypoint dialect;
- `$schema` in an ordinary subschema without a local resource id does not
  switch instance-validation dialect;
- `validate_schema` reports non-string `$schema` values;
- `validate_schema` reports `$schema` URIs without a scheme;
- `validate_schema` reports non-normalized `$schema` URIs;
- `validate_schema` accepts normalized known `$schema` URIs with an empty
  fragment;
- `validate_schema` reports `$schema` in ordinary non-resource subschemas;
- `validate_schema` accepts `$schema` in embedded schema resources with local
  identifiers;
- `validate_schema` reports schemas that violate a known metaschema;
- `validate_schema` accepts schemas that satisfy a known metaschema;
- `validate_schema` reports unknown unretrievable metaschema URIs;
- `validate_schema` uses retriever-provided metaschemas for unknown metaschema
  URIs;
- embedded schema resources validate against their own identified metaschema;
- `validate_schema` rejects retriever-provided Draft2019-09 and Draft2020-12
  metaschemas that require an unknown vocabulary;
- `validate_schema` accepts a retriever-provided metaschema with an optional
  unknown vocabulary;
- `validate_schema` accepts a no-validation-vocabulary metaschema for schema
  syntax not constrained by that metaschema;
- embedded schema resources with a metaschema that requires an unknown
  vocabulary report the error at the embedded resource's `$schema`;
- schemas without `$schema` are validated against the explicit public
  entrypoint metaschema;
- bundled official metaschema retrieval returns exact Draft03, Draft04,
  Draft06, Draft07, Draft2019-09, and Draft2020-12 metaschemas rather than
  reusing one draft's metaschema for another draft;
- official Draft07, Draft2019-09, and Draft2020-12 metaschemas validate nested
  `definitions` / `$defs` schemas recursively;
- bundled Draft2020-12 vocabulary metaschema resources resolve without network
  or test fixtures, including `meta/format-assertion`;
- embedded resources with their own `$schema` are validated as separate schema
  resources rather than being forced through the enclosing metaschema;
- embedded Draft2019-09 schema resources under a Draft2020-12 root are indexed
  with Draft2019-09 schema-container rules, including tuple-item `$id`
  declarations;
- embedded Draft2020-12 schema resources under a Draft2019-09 root register
  `$dynamicAnchor` declarations for `$dynamicRef` resolution;
- `29/29` executable local cases pass.

## Output Content Corpus Gate

Runner:

```sh
opam exec -- dune exec ./test/test_output_content_suite.exe
```

Expected result:

- `test/suite/output-tests/draft2019-09/content` is parsed directly;
- `test/suite/output-tests/draft2020-12/content` is parsed directly;
- generated `Basic` output is validated against each fixture's `output.basic`
  schema;
- each fixture's `output.basic` schema resolves the corresponding upstream
  `output-schema.json`;
- `4/4` Draft2019-09 output content cases pass.
- `4/4` Draft2020-12 output content cases pass.

## Output Structure Local Gate

Runner:

```sh
opam exec -- dune exec ./test/test_output_structure_suite.exe
```

Expected result:

- Draft2019-09 `flag`, `basic`, `detailed`, and `verbose` structure cases pass:
  `48/48`;
- Draft2020-12 `flag`, `basic`, `detailed`, and `verbose` structure cases pass:
  `49/49`;
- every generated output validates against the corresponding upstream
  `output-schema.json`;
- `basic` failed output is a flat list of output units for `allOf` and
  `anyOf`, and for zero-match `oneOf`;
- `detailed` failed output keeps nested applicator errors for `allOf`, `anyOf`,
  zero-match `oneOf`, array applicators, and object applicators;
- `oneOf` multi-match and `not` errors are exposed as keyword output units;
- selected `then` and `else` branch errors expose the selected branch keyword
  location;
- `detailed` selected `then` and `else` branch errors keep the selected branch
  keyword location without inventing an untested parent node;
- unresolved `$ref` and resolved `$ref` target errors carry
  `absoluteKeywordLocation`;
- Draft2019-09 unresolved `$recursiveRef` and recursive target errors carry
  `absoluteKeywordLocation`;
- Draft2020-12 unresolved `$dynamicRef` and dynamic target errors carry
  `absoluteKeywordLocation`;
- ordinary assertion errors carry `absoluteKeywordLocation` when a base URI is
  available;
- valid verbose output exposes annotation nodes;
- `verbose` failed output includes successful keyword nodes for the local
  object/additionalProperties structure case.
- `verbose` failed output preserves local `allOf` hierarchy.
- `verbose` failed output preserves local `anyOf`, zero-match `oneOf`,
  multi-match `oneOf`, and `not` hierarchy or keyword-unit behavior.
- `verbose` resolved `$ref` output keeps a `$ref` wrapper node with the
  resolved target error nested below it.
- `verbose` conditional output keeps the selected `if`/`then` branch hierarchy.
- `verbose` array applicator output keeps nested child units for `items`,
  Draft2020-12 `prefixItems`, `contains`, and `unevaluatedItems`.
- `verbose` bounded `contains` output exposes explicit `minContains` and
  `maxContains` failures as modifier keyword units.
- `verbose` Draft2019-09 `additionalItems` output keeps nested child units for
  tuple additional item failures.
- `verbose` object applicator output keeps nested child units for
  `patternProperties`, `dependentSchemas`, `propertyNames`, and
  `unevaluatedProperties`.
- `verbose` compatibility `dependencies` output keeps property dependency and
  schema dependency failures under a `dependencies` unit.
- `verbose` direct assertion keyword output is covered by a local keyword
  matrix for numeric, string, array, object, enum, const, dependentRequired,
  and format cases.
- `verbose` Draft2019-09 `$recursiveRef` and Draft2020-12 `$dynamicRef` output
  keep the reference wrapper node and the resolved target error below it.

## Validation Corpus Gates

Runners:

```sh
opam exec -- dune exec ./test/test_suite_draft3.exe
opam exec -- dune exec ./test/test_suite_draft4.exe
opam exec -- dune exec ./test/test_suite_draft6.exe
opam exec -- dune exec ./test/test_suite_draft7.exe
opam exec -- dune exec ./test/test_suite_draft2019_09.exe
opam exec -- dune exec ./test/test_suite_draft2020_12.exe
```

Expected totals:

- Draft03: `551/551`
- Draft04: `916/916`
- Draft06: `1208/1208`
- Draft07: `1575/1575`
- Draft2019-09: `2008/2008`
- Draft2020-12: `2060/2060`

Total public validation corpus coverage: `8318/8318`.

## Release Surface Search Gate

Before release, code and package metadata should not expose removed draft
surfaces, implicit default APIs, or stale draft-only package claims.

Useful checks:

```sh
rg --hidden --no-ignore '<removed-draft-identifiers>' lib test dune-project *.opam
rg --hidden --no-ignore '<default-validation-entrypoints>' lib test dune-project *.opam
rg --hidden --no-ignore '<stale-draft-only-claims>' README.md dune-project *.opam
```

Expected result: no release-facing matches.
