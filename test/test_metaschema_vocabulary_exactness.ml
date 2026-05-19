open Jsonschema_validation

let j = Yojson.Safe.from_string

let check_valid name expected validator instance =
  Alcotest.(check bool) name expected (Draft2020_12.is_valid validator instance)

let check_valid_2019 name expected validator instance =
  Alcotest.(check bool) name expected (Draft2019_09.is_valid validator instance)

let check_valid_07 name expected validator instance =
  Alcotest.(check bool) name expected (Draft07.is_valid validator instance)

let schema_error_to_string (error : Jsonschema_validation.error) =
  Printf.sprintf "%s\t%s\t%s"
    (Jsonschema_core.Json_pointer.to_string error.instance_path)
    error.keyword error.message

let rec flatten_schema_errors (error : Jsonschema_validation.error) =
  error :: List.concat_map flatten_schema_errors error.context

let check_no_schema_errors name errors =
  if errors <> [] then
    Alcotest.failf "%s\nunexpected errors:\n%s" name
      (errors
      |> List.concat_map flatten_schema_errors
      |> List.map schema_error_to_string
      |> String.concat "\n")

let has_schema_error ~path ~keyword errors =
  let rec has_error (error : Jsonschema_validation.error) =
    Jsonschema_core.Json_pointer.to_string error.instance_path = path
    && error.keyword = keyword
    || List.exists has_error error.context
  in
  List.exists has_error errors

let check_schema_error name ~path ~keyword errors =
  if not (has_schema_error ~path ~keyword errors) then
    Alcotest.failf "%s\nexpected path=%s keyword=%s\nactual errors:\n%s" name
      path keyword
      (errors
      |> List.concat_map flatten_schema_errors
      |> List.map schema_error_to_string
      |> String.concat "\n")

let custom_metaschema_uri = "https://example.com/metaschema/custom"

let custom_metaschema =
  j
    {|{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "$id": "https://example.com/metaschema/custom",
  "type": "object",
  "properties": {
    "x-string": { "type": "string" }
  }
}|}

let custom_metaschema_retriever uri =
  if Uri.to_string uri = custom_metaschema_uri then Some custom_metaschema
  else None

let required_unknown_vocabulary_metaschema_uri =
  "https://example.com/metaschema/requires-unknown-vocabulary"

let required_unknown_vocabulary_metaschema =
  j
    {|{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "$id": "https://example.com/metaschema/requires-unknown-vocabulary",
  "$vocabulary": {
    "https://json-schema.org/draft/2020-12/vocab/core": true,
    "https://json-schema.org/draft/2020-12/vocab/applicator": true,
    "https://json-schema.org/draft/2020-12/vocab/validation": true,
    "https://example.com/vocab/custom-required": true
  },
  "type": "object"
}|}

let draft2019_required_unknown_vocabulary_metaschema_uri =
  "https://example.com/metaschema/draft2019-requires-unknown-vocabulary"

let draft2019_required_unknown_vocabulary_metaschema =
  j
    {|{
  "$schema": "https://json-schema.org/draft/2019-09/schema",
  "$id": "https://example.com/metaschema/draft2019-requires-unknown-vocabulary",
  "$vocabulary": {
    "https://json-schema.org/draft/2019-09/vocab/core": true,
    "https://json-schema.org/draft/2019-09/vocab/applicator": true,
    "https://json-schema.org/draft/2019-09/vocab/validation": true,
    "https://example.com/vocab/custom-required": true
  },
  "type": "object"
}|}

let optional_unknown_vocabulary_metaschema_uri =
  "https://example.com/metaschema/optional-unknown-vocabulary"

let optional_unknown_vocabulary_metaschema =
  j
    {|{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "$id": "https://example.com/metaschema/optional-unknown-vocabulary",
  "$vocabulary": {
    "https://json-schema.org/draft/2020-12/vocab/core": true,
    "https://json-schema.org/draft/2020-12/vocab/applicator": true,
    "https://json-schema.org/draft/2020-12/vocab/validation": true,
    "https://example.com/vocab/custom-optional": false
  },
  "type": "object"
}|}

let no_validation_vocabulary_metaschema_uri =
  "https://example.com/metaschema/no-validation-vocabulary"

let no_validation_vocabulary_metaschema =
  j
    {|{
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "$id": "https://example.com/metaschema/no-validation-vocabulary",
  "$vocabulary": {
    "https://json-schema.org/draft/2020-12/vocab/core": true,
    "https://json-schema.org/draft/2020-12/vocab/applicator": true
  },
  "type": "object"
}|}

let vocabulary_metaschema_retriever uri =
  match Uri.to_string uri with
  | uri when uri = custom_metaschema_uri -> Some custom_metaschema
  | uri when uri = required_unknown_vocabulary_metaschema_uri ->
      Some required_unknown_vocabulary_metaschema
  | uri when uri = draft2019_required_unknown_vocabulary_metaschema_uri ->
      Some draft2019_required_unknown_vocabulary_metaschema
  | uri when uri = optional_unknown_vocabulary_metaschema_uri ->
      Some optional_unknown_vocabulary_metaschema
  | uri when uri = no_validation_vocabulary_metaschema_uri ->
      Some no_validation_vocabulary_metaschema
  | _ -> None

let test_root_schema_uri_selects_known_dialect () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "prefixItems": [
      {"type": "string"}
    ]
  }|}
  in
  let validator = Draft07.compile schema in
  check_valid_07 "root $schema selects Draft2020-12 behavior" false validator
    (j {|[1]|});
  check_valid_07 "root $schema keeps selected behavior for valid data" true
    validator (j {|["ok"]|})

let test_unknown_schema_uri_keeps_entrypoint_dialect () =
  let schema =
    j
      {|{
    "$schema": "https://example.com/custom/unknown-metaschema",
    "prefixItems": [
      {"type": "string"}
    ]
  }|}
  in
  let validator_2020 = Draft2020_12.compile schema in
  let validator_2019 = Draft2019_09.compile schema in
  check_valid "unknown $schema keeps Draft2020-12 entrypoint dialect" false
    validator_2020 (j {|[1]|});
  check_valid_2019 "unknown $schema keeps Draft2019-09 entrypoint dialect" true
    validator_2019 (j {|[1]|})

let test_subschema_schema_uri_without_resource_id_does_not_switch_dialect () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "properties": {
      "value": {
        "$schema": "https://json-schema.org/draft/2020-12/schema",
        "prefixItems": [
          {"type": "string"}
        ]
      }
    }
  }|}
  in
  let validator = Draft2019_09.compile schema in
  check_valid_2019
    "subschema $schema without $id does not change instance validation dialect"
    true validator (j {|{"value":[1]}|})

let test_schema_keyword_value_must_be_string_uri () =
  let schema = j {|{
    "$schema": 1,
    "type": "string"
  }|} in
  Draft2020_12.validate_schema schema
  |> check_schema_error "$schema non-string value is a schema error"
       ~path:"/$schema" ~keyword:"$schema"

let test_schema_keyword_uri_requires_scheme () =
  let schema =
    j
      {|{
    "$schema": "json-schema.org/draft/2020-12/schema",
    "type": "string"
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_schema_error "$schema URI without scheme is a schema error"
       ~path:"/$schema" ~keyword:"$schema"

let test_schema_keyword_uri_must_be_normalized () =
  let schema =
    j
      {|{
    "$schema": "HTTPS://JSON-SCHEMA.ORG/draft/2020-12/schema",
    "type": "string"
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_schema_error "$schema non-normalized URI is a schema error"
       ~path:"/$schema" ~keyword:"$schema"

let test_normalized_schema_uri_with_fragment_is_valid () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema#",
    "type": "string"
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_no_schema_errors
       "normalized known $schema URI with empty fragment is valid"

let test_subschema_schema_keyword_reports_schema_error () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "properties": {
      "value": {
        "$schema": "https://json-schema.org/draft/2020-12/schema",
        "type": "array"
      }
    }
  }|}
  in
  Draft2019_09.validate_schema schema
  |> check_schema_error "$schema in an ordinary subschema is a schema error"
       ~path:"/properties/value/$schema" ~keyword:"$schema"

let test_embedded_resource_schema_keyword_is_schema_valid () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$id": "https://example.com/root",
    "$defs": {
      "legacy": {
        "$schema": "https://json-schema.org/draft/2019-09/schema",
        "$id": "legacy",
        "items": [
          {"$id": "legacy-head", "type": "string"}
        ]
      }
    }
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_no_schema_errors
       "embedded resource $schema with local $id is schema-valid"

let test_schema_validates_against_known_metaschema () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "minLength": -1
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_schema_error "schema violates known metaschema" ~path:"/minLength"
       ~keyword:"minimum"

let test_schema_valid_against_known_metaschema () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "minLength": 1
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_no_schema_errors "schema is valid against known metaschema"

let test_unknown_unretrievable_metaschema_is_schema_error () =
  let schema =
    j
      {|{
    "$schema": "https://example.com/metaschema/missing",
    "type": "string"
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_schema_error "unretrievable metaschema is a schema error"
       ~path:"/$schema" ~keyword:"$schema"

let test_unknown_retrievable_metaschema_validates_schema () =
  let schema =
    j
      {|{
    "$schema": "https://example.com/metaschema/custom",
    "x-string": 1
  }|}
  in
  Draft2020_12.validate_schema ~retriever:custom_metaschema_retriever schema
  |> check_schema_error "retrieved metaschema validates schema"
       ~path:"/x-string" ~keyword:"type"

let test_embedded_resource_validates_against_own_metaschema () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$id": "https://example.com/root",
    "$defs": {
      "child": {
        "$schema": "https://example.com/metaschema/custom",
        "$id": "child",
        "x-string": 1
      }
    }
  }|}
  in
  Draft2020_12.validate_schema ~retriever:custom_metaschema_retriever schema
  |> check_schema_error "embedded resource validates against its own metaschema"
       ~path:"/$defs/child/x-string" ~keyword:"type"

let test_required_unknown_vocabulary_is_schema_error () =
  let schema =
    j
      {|{
    "$schema": "https://example.com/metaschema/requires-unknown-vocabulary",
    "type": "string"
  }|}
  in
  Draft2020_12.validate_schema ~retriever:vocabulary_metaschema_retriever schema
  |> check_schema_error "required unknown vocabulary is a schema error"
       ~path:"/$schema" ~keyword:"$vocabulary"

let test_draft2019_required_unknown_vocabulary_is_schema_error () =
  let schema =
    j
      {|{
    "$schema": "https://example.com/metaschema/draft2019-requires-unknown-vocabulary",
    "type": "string"
  }|}
  in
  Draft2019_09.validate_schema ~retriever:vocabulary_metaschema_retriever schema
  |> check_schema_error
       "Draft2019-09 required unknown vocabulary is a schema error"
       ~path:"/$schema" ~keyword:"$vocabulary"

let test_optional_unknown_vocabulary_is_schema_valid () =
  let schema =
    j
      {|{
    "$schema": "https://example.com/metaschema/optional-unknown-vocabulary",
    "type": "string"
  }|}
  in
  Draft2020_12.validate_schema ~retriever:vocabulary_metaschema_retriever schema
  |> check_no_schema_errors
       "optional unknown vocabulary does not reject the schema"

let test_no_validation_vocabulary_keeps_validation_keywords_schema_valid () =
  let schema =
    j
      {|{
    "$schema": "https://example.com/metaschema/no-validation-vocabulary",
    "minimum": -1
  }|}
  in
  Draft2020_12.validate_schema ~retriever:vocabulary_metaschema_retriever schema
  |> check_no_schema_errors
       "schema using a no-validation vocabulary metaschema ignores validation \
        keyword syntax"

let test_embedded_required_unknown_vocabulary_is_schema_error () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$id": "https://example.com/root",
    "$defs": {
      "child": {
        "$schema": "https://example.com/metaschema/requires-unknown-vocabulary",
        "$id": "child",
        "type": "string"
      }
    }
  }|}
  in
  Draft2020_12.validate_schema ~retriever:vocabulary_metaschema_retriever schema
  |> check_schema_error
       "embedded resource required unknown vocabulary is a schema error"
       ~path:"/$defs/child/$schema" ~keyword:"$vocabulary"

let test_schema_without_schema_uses_entrypoint_metaschema () =
  let schema = j {|{
    "minLength": -1
  }|} in
  Draft2020_12.validate_schema schema
  |> check_schema_error
       "schema without $schema is validated by the public entrypoint dialect"
       ~path:"/minLength" ~keyword:"minimum"

let test_draft04_boolean_schema_rejected_by_entrypoint_metaschema () =
  Draft04.validate_schema (`Bool true)
  |> check_schema_error "Draft04 entrypoint metaschema rejects boolean schemas"
       ~path:"" ~keyword:"type"

let string_member name = function
  | `Assoc pairs -> (
      match List.assoc_opt name pairs with
      | Some (`String s) -> Some s
      | _ -> None)
  | _ -> None

let require_bundled_metaschema uri =
  match metaschema_retriever (Uri.of_string uri) with
  | Some json -> json
  | None -> Alcotest.failf "bundled metaschema not found: %s" uri

let check_metaschema_id label ~uri ~field ~expected =
  let metaschema = require_bundled_metaschema uri in
  match string_member field metaschema with
  | Some actual -> Alcotest.(check string) label expected actual
  | None -> Alcotest.failf "%s: missing string member %s" label field

let test_bundled_metaschema_retriever_returns_exact_public_drafts () =
  [
    ( "Draft03",
      "http://json-schema.org/draft-03/schema",
      "id",
      "http://json-schema.org/draft-03/schema#" );
    ( "Draft04",
      "http://json-schema.org/draft-04/schema",
      "id",
      "http://json-schema.org/draft-04/schema#" );
    ( "Draft06",
      "http://json-schema.org/draft-06/schema",
      "$id",
      "http://json-schema.org/draft-06/schema#" );
    ( "Draft07",
      "http://json-schema.org/draft-07/schema",
      "$id",
      "http://json-schema.org/draft-07/schema#" );
    ( "Draft2019-09",
      "https://json-schema.org/draft/2019-09/schema",
      "$id",
      "https://json-schema.org/draft/2019-09/schema" );
    ( "Draft2020-12",
      "https://json-schema.org/draft/2020-12/schema",
      "$id",
      "https://json-schema.org/draft/2020-12/schema" );
  ]
  |> List.iter (fun (label, uri, field, expected) ->
         check_metaschema_id label ~uri ~field ~expected)

let test_draft07_official_metaschema_recurses_into_definitions () =
  let schema =
    j
      {|{
    "$schema": "http://json-schema.org/draft-07/schema#",
    "definitions": {
      "bad": {
        "minLength": -1
      }
    }
  }|}
  in
  Draft07.validate_schema schema
  |> check_schema_error
       "Draft07 official metaschema validates definition schemas recursively"
       ~path:"/definitions/bad/minLength" ~keyword:"minimum"

let test_draft2019_official_metaschema_recurses_into_defs () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "$defs": {
      "bad": {
        "minLength": -1
      }
    }
  }|}
  in
  Draft2019_09.validate_schema schema
  |> check_schema_error
       "Draft2019-09 official metaschema validates $defs recursively"
       ~path:"/$defs/bad/minLength" ~keyword:"minimum"

let test_draft2020_official_metaschema_recurses_into_defs () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$defs": {
      "bad": {
        "minLength": -1
      }
    }
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_schema_error
       "Draft2020-12 official metaschema validates $defs recursively"
       ~path:"/$defs/bad/minLength" ~keyword:"minimum"

let test_draft2020_official_vocabulary_refs_resolve_locally () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "unevaluatedProperties": {
      "minLength": -1
    }
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_schema_error
       "Draft2020-12 official unevaluated vocabulary metaschema resolves \
        locally"
       ~path:"/unevaluatedProperties/minLength" ~keyword:"minimum"

let test_draft2020_format_assertion_meta_resource_is_bundled () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/meta/format-assertion",
    "format": 1
  }|}
  in
  Draft2020_12.validate_schema schema
  |> check_schema_error
       "Draft2020-12 format-assertion vocabulary metaschema is bundled"
       ~path:"/format" ~keyword:"type"

let test_embedded_2019_tuple_item_ids_are_indexed_under_2020_root () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$id": "https://example.com/root",
    "$ref": "legacy-head",
    "$defs": {
      "legacy": {
        "$schema": "https://json-schema.org/draft/2019-09/schema",
        "$id": "legacy",
        "items": [
          {
            "$id": "legacy-head",
            "type": "string"
          }
        ]
      }
    }
  }|}
  in
  let validator = Draft2020_12.compile schema in
  check_valid "embedded Draft2019-09 tuple item $id resolves" true validator
    (`String "ok");
  check_valid "embedded Draft2019-09 tuple item validation applies" false
    validator (`Int 1)

let test_embedded_2020_dynamic_anchor_registered_under_2019_root () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "$id": "https://example.com/root",
    "$ref": "modern",
    "$defs": {
      "modern": {
        "$schema": "https://json-schema.org/draft/2020-12/schema",
        "$id": "modern",
        "type": "array",
        "items": {
          "$dynamicRef": "#item"
        },
        "$defs": {
          "item": {
            "$dynamicAnchor": "item",
            "type": "integer"
          }
        }
      }
    }
  }|}
  in
  let validator = Draft2019_09.compile schema in
  check_valid_2019 "embedded Draft2020-12 dynamic anchor resolves" true
    validator (j {|[1, 2]|});
  check_valid_2019 "embedded Draft2020-12 dynamic anchor validates target" false
    validator (j {|[1, "x"]|})

let () =
  Alcotest.run "metaschema-vocabulary-exactness"
    [
      ( "$schema dialect selection",
        [
          Alcotest.test_case "root $schema URI selects a known dialect" `Quick
            test_root_schema_uri_selects_known_dialect;
          Alcotest.test_case "unknown $schema URI keeps the entrypoint dialect"
            `Quick test_unknown_schema_uri_keeps_entrypoint_dialect;
          Alcotest.test_case
            "subschema $schema without resource id does not switch dialect"
            `Quick
            test_subschema_schema_uri_without_resource_id_does_not_switch_dialect;
        ] );
      ( "$schema keyword schema validity",
        [
          Alcotest.test_case "$schema value must be a string URI" `Quick
            test_schema_keyword_value_must_be_string_uri;
          Alcotest.test_case "$schema URI must contain a scheme" `Quick
            test_schema_keyword_uri_requires_scheme;
          Alcotest.test_case "$schema URI must be normalized" `Quick
            test_schema_keyword_uri_must_be_normalized;
          Alcotest.test_case
            "$schema normalized URI with empty fragment is valid" `Quick
            test_normalized_schema_uri_with_fragment_is_valid;
          Alcotest.test_case "$schema in ordinary subschema is a schema error"
            `Quick test_subschema_schema_keyword_reports_schema_error;
          Alcotest.test_case
            "$schema in embedded resource with local id is valid" `Quick
            test_embedded_resource_schema_keyword_is_schema_valid;
        ] );
      ( "$schema metaschema validation",
        [
          Alcotest.test_case "schema validates against known metaschema" `Quick
            test_schema_validates_against_known_metaschema;
          Alcotest.test_case
            "schema valid against known metaschema has no schema errors" `Quick
            test_schema_valid_against_known_metaschema;
          Alcotest.test_case "unretrievable metaschema is a schema error" `Quick
            test_unknown_unretrievable_metaschema_is_schema_error;
          Alcotest.test_case "retrievable unknown metaschema validates schema"
            `Quick test_unknown_retrievable_metaschema_validates_schema;
          Alcotest.test_case
            "embedded resource validates against own metaschema" `Quick
            test_embedded_resource_validates_against_own_metaschema;
          Alcotest.test_case "required unknown vocabulary is a schema error"
            `Quick test_required_unknown_vocabulary_is_schema_error;
          Alcotest.test_case
            "Draft2019-09 required unknown vocabulary is a schema error" `Quick
            test_draft2019_required_unknown_vocabulary_is_schema_error;
          Alcotest.test_case "optional unknown vocabulary is schema-valid"
            `Quick test_optional_unknown_vocabulary_is_schema_valid;
          Alcotest.test_case
            "no-validation vocabulary keeps validation keywords schema-valid"
            `Quick
            test_no_validation_vocabulary_keeps_validation_keywords_schema_valid;
          Alcotest.test_case
            "embedded required unknown vocabulary is a schema error" `Quick
            test_embedded_required_unknown_vocabulary_is_schema_error;
          Alcotest.test_case "schema without $schema uses entrypoint metaschema"
            `Quick test_schema_without_schema_uses_entrypoint_metaschema;
          Alcotest.test_case
            "Draft04 entrypoint metaschema rejects boolean schemas" `Quick
            test_draft04_boolean_schema_rejected_by_entrypoint_metaschema;
          Alcotest.test_case
            "bundled metaschema retriever returns exact public drafts" `Quick
            test_bundled_metaschema_retriever_returns_exact_public_drafts;
          Alcotest.test_case
            "Draft07 official metaschema recurses into definitions" `Quick
            test_draft07_official_metaschema_recurses_into_definitions;
          Alcotest.test_case
            "Draft2019-09 official metaschema recurses into $defs" `Quick
            test_draft2019_official_metaschema_recurses_into_defs;
          Alcotest.test_case
            "Draft2020-12 official metaschema recurses into $defs" `Quick
            test_draft2020_official_metaschema_recurses_into_defs;
          Alcotest.test_case
            "Draft2020-12 official vocabulary metaschema refs resolve locally"
            `Quick test_draft2020_official_vocabulary_refs_resolve_locally;
          Alcotest.test_case
            "Draft2020-12 format-assertion metaschema resource is bundled"
            `Quick test_draft2020_format_assertion_meta_resource_is_bundled;
        ] );
      ( "embedded dialect resources",
        [
          Alcotest.test_case
            "embedded Draft2019-09 tuple item ids are indexed under \
             Draft2020-12 root"
            `Quick test_embedded_2019_tuple_item_ids_are_indexed_under_2020_root;
          Alcotest.test_case
            "embedded Draft2020-12 dynamic anchors are registered under \
             Draft2019-09 root"
            `Quick test_embedded_2020_dynamic_anchor_registered_under_2019_root;
        ] );
    ]
