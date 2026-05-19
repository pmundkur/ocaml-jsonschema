# Normative Hierarchy

This document defines how implementation decisions and release claims are
ranked when sources disagree or have different scopes.

## Priority Order

1. Published JSON Schema specifications for the supported drafts.
2. JSON-Schema-Test-Suite validation corpus for the supported drafts.
3. Local package tests that cover implementation details not isolated by the
   upstream corpus.
4. Public package documentation.
5. Working notes and local investigation files.

Working notes can guide implementation work, but they are not release
documentation and are not required by users of the package.

## Specification Scope

The public conformance claim is 100% JSON Schema Core and Validation
conformance for the supported public draft modules. JSON Hyper-Schema is a
separate specification and is outside this release's public API and conformance
claim.

## Draft Selection

Draft behavior is selected by explicit OCaml modules. A schema is not validated
through an implicit default draft.

Supported public modules:

- `Jsonschema_validation.Draft03`
- `Jsonschema_validation.Draft04`
- `Jsonschema_validation.Draft06`
- `Jsonschema_validation.Draft07`
- `Jsonschema_validation.Draft2019_09`
- `Jsonschema_validation.Draft2020_12`

## Evidence Boundary

Validation conformance claims are made only for the public modules listed
above.

Output and annotation collection are separate JSON Schema concerns. They are
part of the public result API only through `compile_result` and `evaluate`, and
only for the coverage documented in the conformance matrix.

## Retriever Boundary

Retriever callbacks return already parsed JSON resources. They do not carry
transport metadata such as HTTP `Content-Type`.

When a schema or metaschema URI is retrieved from a transport that has a media
type, media-type enforcement is the caller/retriever responsibility. The
library's conformance boundary begins after a JSON resource has been supplied
to the registry.

## Dependency Semantics

JSON Schema regular-expression behavior depends on ECMAScript
regular-expression semantics and is implemented through `ocaml-ecma-regex`.

IDN hostname and IDN email behavior depends on IDNA processing and is
implemented through `ocaml-idna`.
