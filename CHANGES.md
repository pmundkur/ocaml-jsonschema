# Changes

## Unreleased

- Added explicit validation modules for Draft03, Draft04, Draft06, Draft07,
  Draft2019-09, and Draft2020-12.
- Kept draft selection explicit; no default top-level validation API is
  exposed.
- Switched JSON Schema regular-expression semantics to `ocaml-ecma-regex`.
- Hardened IDN hostname and IDN email validation through `ocaml-idna`.
- Added draft-aware format tables and format assertion behavior.
- Added a numeric exactness runner for large JSON integer literals, covering
  `multipleOf`, minimum/maximum bounds, exclusive bounds, and legacy
  `divisibleBy` behavior without relying on binary-float rounding.
- Added an initial result API with root metadata annotations and basic output
  smoke coverage.
- Added an annotation corpus runner for `meta-data.json`, `applicators.json`,
  `content.json`, `core.json`, `format.json`, `unevaluated.json`, and
  `unknown.json`: `125/125` executable draft-compatible cases.
- Added an output content corpus runner for Draft2019-09 and Draft2020-12
  `basic` output fixtures: `8/8` executable cases.
- Added an output structure local runner for Draft2019-09 and Draft2020-12
  `flag`, `basic`, `detailed`, and `verbose` output forms: `97/97` executable
  cases.
- Added a metaschema/dialect exactness runner for root `$schema` selection,
  unknown `$schema` URI fallback, non-resource subschema behavior,
  `validate_schema` checks for `$schema` URI string, scheme, normalization and
  placement, validation against known and retriever-provided metaschemas,
  unresolved-metaschema reporting, bundled official metaschema resources,
  entrypoint metaschema validation for schemas without `$schema`, recursive
  official metaschema validation for nested schema containers, local
  Draft2020-12 vocabulary metaschema resolution, required/optional/no-validation
  vocabulary behavior, exact public draft metaschema retrieval, and embedded
  schema resources that switch dialect through `$schema`: `29/29` executable
  cases.
- Split `Basic`, `Detailed`, and `Verbose` output construction so `Basic`
  emits flat errors, `Detailed` preserves nested applicator errors, and
  `Verbose` can expose successful keyword nodes plus covered applicator,
  reference, and conditional hierarchy cases.
- Added output structure coverage for `anyOf` and zero-match `oneOf` child
  context propagation, `oneOf` multi-match errors, `not`, selected
  `then`/`else` branch errors, unresolved and resolved `$ref` locations,
  Draft2019-09 `$recursiveRef`, Draft2020-12 `$dynamicRef`, absolute keyword
  locations for error output units, valid verbose annotation nodes, verbose
  `allOf`, `anyOf`, zero-match `oneOf`, multi-match `oneOf`, and `not`
  hierarchy or keyword-unit behavior, verbose resolved `$ref` wrapper nodes,
  and verbose selected conditional branch hierarchy, plus verbose array/object
  applicator hierarchy for `items`, `prefixItems`, `contains`,
  `unevaluatedItems`, `patternProperties`, Draft2019-09 `additionalItems`,
  compatibility `dependencies`, `dependentSchemas`, `propertyNames`, and
  `unevaluatedProperties`, explicit `minContains` / `maxContains` modifier
  keyword units, and a verbose direct assertion keyword matrix.
- Passed the public JSON-Schema-Test-Suite validation corpus: `8318/8318`.
- Documented the release conformance boundary for JSON Schema Core and
  Validation, with JSON Hyper-Schema explicitly out of scope.
