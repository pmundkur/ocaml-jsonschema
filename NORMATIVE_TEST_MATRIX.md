# Normative Test Matrix

This document records the validation corpus evidence for the public draft
modules.

The validation evidence comes from the local JSON-Schema-Test-Suite validation
corpus under `test/suite/tests`.

| Public module | Corpus directory | Mandatory | Optional | Format | Total |
|---|---|---:|---:|---:|---:|
| `Draft03` | `draft3` | 434/434 | 22/22 | 95/95 | 551/551 |
| `Draft04` | `draft4` | 615/615 | 100/100 | 201/201 | 916/916 |
| `Draft06` | `draft6` | 834/834 | 106/106 | 268/268 | 1208/1208 |
| `Draft07` | `draft7` | 922/922 | 118/118 | 535/535 | 1575/1575 |
| `Draft2019_09` | `draft2019-09` | 1250/1250 | 158/158 | 600/600 | 2008/2008 |
| `Draft2020_12` | `draft2020-12` | 1290/1290 | 162/162 | 608/608 | 2060/2060 |

Total public validation corpus coverage: `8318/8318`.

## Numeric Exactness Coverage

Numeric exactness is covered by `test/test_numeric_exactness.ml`.

Current numeric exactness assertion coverage:

| Surface | Covered Assertions |
|---|---:|
| Draft2020-12 `multipleOf` over large integer literals | 1/1 |
| Draft2020-12 inclusive numeric bounds over large integer literals | 2/2 |
| Draft2020-12 exclusive numeric bounds over large integer literals | 2/2 |
| Draft04 boolean exclusive bounds over large integer literals | 2/2 |
| Draft03 legacy `divisibleBy` over large integer literals | 1/1 |

Total numeric exactness assertion coverage: `8/8`, exercised by `7/7`
Alcotest cases.

This runner is separate from the validation corpus count. It proves boundary
cases where JSON integer literals must not be collapsed through binary-float
rounding or native-integer conversion.

## Result And Output Smoke Coverage

The result API is covered by `test/test_result_output_api.ml`.

Current result/output smoke coverage:

- public `compile_result` / `evaluate` availability for all six explicit draft
  modules;
- root metadata annotation value, instance location, schema location, and
  keyword location;
- Draft2020-12 basic output for a root `readOnly` annotation;
- failed-validation annotation dropping.

## Annotation Corpus Coverage

The current upstream annotation corpus is covered by
`test/test_annotations_suite.ml`.

Current annotation corpus coverage:

| Source | Upstream Assertions | Draft-Compatible Executable Cases |
|---|---:|---:|
| `test/suite/annotations/tests/meta-data.json` | 7 | 30/30 |
| `test/suite/annotations/tests/applicators.json` | 24 | 40/40 |
| `test/suite/annotations/tests/content.json` | 7 | 10/10 |
| `test/suite/annotations/tests/core.json` | 4 | 4/4 |
| `test/suite/annotations/tests/format.json` | 1 | 6/6 |
| `test/suite/annotations/tests/unevaluated.json` | 40 | 29/29 |
| `test/suite/annotations/tests/unknown.json` | 1 | 6/6 |

Total annotation corpus coverage: `84` upstream assertions expanded to
`125/125` draft-compatible executable cases.

## Metaschema And Dialect Resource Coverage

The targeted metaschema/dialect runner is covered by
`test/test_metaschema_vocabulary_exactness.ml`.

Current metaschema/dialect local coverage:

| Surface | Executable Cases |
|---|---:|
| Root `$schema` URI selects a known dialect | 1/1 |
| Unknown `$schema` URI keeps the explicit public entrypoint dialect | 1/1 |
| `$schema` in a non-resource subschema does not switch instance-validation dialect | 1/1 |
| `$schema` non-string value is reported by `validate_schema` | 1/1 |
| `$schema` URI without a scheme is reported by `validate_schema` | 1/1 |
| `$schema` non-normalized URI is reported by `validate_schema` | 1/1 |
| Normalized known `$schema` URI with empty fragment is accepted by `validate_schema` | 1/1 |
| `$schema` in an ordinary non-resource subschema is reported by `validate_schema` | 1/1 |
| `$schema` in an embedded resource with local `$id` is accepted by `validate_schema` | 1/1 |
| Schema invalid against a known metaschema is reported by `validate_schema` | 1/1 |
| Schema valid against a known metaschema is accepted by `validate_schema` | 1/1 |
| Unknown unretrievable metaschema is reported by `validate_schema` | 1/1 |
| Unknown retrievable metaschema is used by `validate_schema` | 1/1 |
| Embedded resource validates against its own metaschema | 1/1 |
| Required unknown Draft2020-12 vocabulary is reported by `validate_schema` | 1/1 |
| Required unknown Draft2019-09 vocabulary is reported by `validate_schema` | 1/1 |
| Optional unknown vocabulary is accepted by `validate_schema` | 1/1 |
| No-validation vocabulary keeps validation keywords schema-valid | 1/1 |
| Embedded required unknown vocabulary is reported by `validate_schema` | 1/1 |
| Schema without `$schema` is validated against the public entrypoint metaschema | 1/1 |
| Draft04 entrypoint metaschema rejects boolean schemas | 1/1 |
| Bundled metaschema retriever returns exact public draft metaschemas | 1/1 |
| Draft07 official metaschema validates `definitions` recursively | 1/1 |
| Draft2019-09 official metaschema validates `$defs` recursively | 1/1 |
| Draft2020-12 official metaschema validates `$defs` recursively | 1/1 |
| Draft2020-12 official vocabulary metaschema references resolve locally | 1/1 |
| Draft2020-12 `meta/format-assertion` resource resolves locally | 1/1 |
| Embedded Draft2019-09 resource under Draft2020-12 root indexes tuple-item `$id` declarations | 1/1 |
| Embedded Draft2020-12 resource under Draft2019-09 root registers `$dynamicAnchor` for `$dynamicRef` resolution | 1/1 |

Total metaschema/dialect local coverage in this runner: `29/29`.

Retrievable-resource media-type handling is a documented API boundary rather
than an executable local runner case: retrievers return already parsed JSON
resources, and caller/retriever code is responsible for transport media-type
checks before handing a resource to the library.

## Output Content Corpus Coverage

The Draft2019-09 and Draft2020-12 output content corpus is covered by
`test/test_output_content_suite.ml`.

Current output content corpus coverage:

| Source | Output Format | Executable Cases |
|---|---|---:|
| `test/suite/output-tests/draft2019-09/content` | `basic` | 4/4 |
| `test/suite/output-tests/draft2020-12/content` | `basic` | 4/4 |

Total output content corpus coverage: `8/8`.

## Output Structure Local Coverage

The local output structure runner is covered by
`test/test_output_structure_suite.ml`.

Current output structure local coverage:

| Draft | Covered Formats | Executable Cases |
|---|---|---:|
| Draft2019-09 | `flag`, `basic`, `detailed`, `verbose` | 48/48 |
| Draft2020-12 | `flag`, `basic`, `detailed`, `verbose` | 49/49 |

Total output structure local coverage: `97/97`.

This runner proves schema-valid output objects, flat `basic` errors,
hierarchical `detailed` errors, `anyOf` and `oneOf` child context propagation,
`not` keyword errors, selected `then`/`else` branch errors, unresolved and
resolved `$ref` locations, absolute keyword locations for error output units,
Draft2019-09 `$recursiveRef`, Draft2020-12 `$dynamicRef`, valid annotation
output nodes, detailed array/object applicator hierarchy, successful keyword
nodes in `verbose`, verbose `allOf`, `anyOf`, zero-match `oneOf`,
multi-match `oneOf`, `not`, resolved `$ref`, selected conditional branch,
array applicator, object applicator, `patternProperties`, direct assertion
keyword, explicit `minContains` / `maxContains` modifier keyword,
Draft2019-09 `additionalItems`, compatibility `dependencies`, recursive
reference, and dynamic reference hierarchy cases for the local cases.

The public conformance claim is 100% JSON Schema Core and Validation
conformance for the supported explicit draft modules. JSON Hyper-Schema is
outside this release claim because the package does not expose a Hyper-Schema
API.
