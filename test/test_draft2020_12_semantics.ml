open Jsonschema_validation

let j = Yojson.Safe.from_string

let is_valid ?retriever schema instance =
  let validator =
    Draft2020_12.compile ?retriever ~format_assertion:true schema
  in
  Draft2020_12.is_valid validator instance

let test_prefix_items_tuple () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "prefixItems": [
      {"type": "string"},
      {"type": "integer"}
    ]
  }|}
  in
  Alcotest.(check bool)
    "tuple positions valid" true
    (is_valid schema (j {|["ok", 1, true]|}));
  Alcotest.(check bool)
    "first position invalid" false
    (is_valid schema (j {|[1, 1]|}));
  Alcotest.(check bool)
    "second position invalid" false
    (is_valid schema (j {|["ok", "bad"]|}))

let test_items_starts_after_prefix_items () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "prefixItems": [
      {"type": "string"}
    ],
    "items": {"type": "integer"}
  }|}
  in
  Alcotest.(check bool)
    "prefix string and tail integers valid" true
    (is_valid schema (j {|["head", 1, 2]|}));
  Alcotest.(check bool)
    "items does not apply to prefix slot" true
    (is_valid schema (j {|["head"]|}));
  Alcotest.(check bool)
    "items applies after prefix slot" false
    (is_valid schema (j {|["head", "tail"]|}))

let test_unevaluated_items_sees_prefix_items () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "prefixItems": [
      {"type": "string"}
    ],
    "unevaluatedItems": false
  }|}
  in
  Alcotest.(check bool)
    "prefix item is evaluated" true
    (is_valid schema (j {|["head"]|}));
  Alcotest.(check bool)
    "tail item is unevaluated" false
    (is_valid schema (j {|["head", 1]|}))

let test_dynamic_ref_same_resource () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$id": "https://example.com/dynamic-ref-same-resource",
    "items": {"$dynamicRef": "#item"},
    "$defs": {
      "item": {
        "$dynamicAnchor": "item",
        "type": "integer"
      }
    }
  }|}
  in
  Alcotest.(check bool)
    "dynamicRef reaches dynamicAnchor" true
    (is_valid schema (j {|[1, 2]|}));
  Alcotest.(check bool)
    "dynamicRef target rejects wrong type" false
    (is_valid schema (j {|[1, "x"]|}))

let test_dynamic_ref_cross_resource_scope () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$id": "https://example.com/dynamic-ref-cross-resource/root",
    "$dynamicAnchor": "node",
    "type": "object",
    "properties": {
      "tag": {"const": "root"}
    },
    "$ref": "extended",
    "$defs": {
      "extended": {
        "$id": "extended",
        "$dynamicAnchor": "node",
        "type": "object",
        "properties": {
          "child": {
            "$dynamicRef": "extended#node"
          }
        }
      }
    }
  }|}
  in
  Alcotest.(check bool)
    "dynamicRef uses outer resource anchor first" true
    (is_valid schema (j {|{"tag":"root","child":{"tag":"root"}}|}));
  Alcotest.(check bool)
    "dynamicRef rejects against outer resource anchor" false
    (is_valid schema (j {|{"tag":"root","child":{"tag":"leaf"}}|}))

let test_dynamic_ref_requires_dynamic_anchor_bookend () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$id": "https://example.com/dynamic-ref-bookend/root",
    "$ref": "list",
    "$defs": {
      "outer": {
        "$dynamicAnchor": "item",
        "type": "string"
      },
      "list": {
        "$id": "list",
        "type": "array",
        "items": {"$dynamicRef": "#item"},
        "$defs": {
          "item": {
            "$anchor": "item"
          }
        }
      }
    }
  }|}
  in
  Alcotest.(check bool)
    "plain $anchor target disables dynamic replacement" true
    (is_valid schema (j {|["ok", 1]|}))

let test_no_validation_vocabulary () =
  let meta_uri = "https://example.com/meta/no-validation" in
  let meta =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2020-12/schema",
    "$id": "https://example.com/meta/no-validation",
    "$vocabulary": {
      "https://json-schema.org/draft/2020-12/vocab/core": true,
      "https://json-schema.org/draft/2020-12/vocab/applicator": true
    }
  }|}
  in
  let retriever uri =
    if Uri.to_string uri = meta_uri then Some meta else None
  in
  let schema =
    j
      {|{
    "$schema": "https://example.com/meta/no-validation",
    "properties": {
      "numberProperty": {"minimum": 10},
      "badProperty": false
    }
  }|}
  in
  Alcotest.(check bool)
    "validation keyword ignored" true
    (is_valid ~retriever schema (j {|{"numberProperty": 1}|}));
  Alcotest.(check bool)
    "applicator keyword still active" false
    (is_valid ~retriever schema (j {|{"badProperty": "x"}|}))

let huge_nonnegative_integer =
  `Intlit "999999999999999999999999999999999999999999"

let schema_with keyword value =
  `Assoc
    [
      ( "$schema",
        `String "https://json-schema.org/draft/2020-12/schema" );
      (keyword, value);
    ]

let test_huge_min_max_length_bounds () =
  Alcotest.(check bool)
    "minLength above max_int rejects representable string" false
    (is_valid
       (schema_with "minLength" huge_nonnegative_integer)
       (`String "abc"));
  Alcotest.(check bool)
    "maxLength above max_int accepts representable string" true
    (is_valid
       (schema_with "maxLength" huge_nonnegative_integer)
       (`String "abc"));
  Alcotest.(check bool)
    "minLength ignores non-string instances" true
    (is_valid (schema_with "minLength" huge_nonnegative_integer) (`Int 1))

let test_huge_min_max_items_bounds () =
  Alcotest.(check bool)
    "minItems above max_int rejects representable array" false
    (is_valid
       (schema_with "minItems" huge_nonnegative_integer)
       (`List [ `Int 1; `Int 2 ]));
  Alcotest.(check bool)
    "maxItems above max_int accepts representable array" true
    (is_valid
       (schema_with "maxItems" huge_nonnegative_integer)
       (`List [ `Int 1; `Int 2 ]));
  Alcotest.(check bool)
    "minItems ignores non-array instances" true
    (is_valid (schema_with "minItems" huge_nonnegative_integer) (`String "x"))

let test_huge_min_max_properties_bounds () =
  let instance = `Assoc [ ("a", `Int 1); ("b", `Int 2) ] in
  Alcotest.(check bool)
    "minProperties above max_int rejects representable object" false
    (is_valid (schema_with "minProperties" huge_nonnegative_integer) instance);
  Alcotest.(check bool)
    "maxProperties above max_int accepts representable object" true
    (is_valid (schema_with "maxProperties" huge_nonnegative_integer) instance);
  Alcotest.(check bool)
    "minProperties ignores non-object instances" true
    (is_valid (schema_with "minProperties" huge_nonnegative_integer) (`List []))

let test_huge_min_max_contains_bounds () =
  let schema keyword =
    `Assoc
      [
        ( "$schema",
          `String "https://json-schema.org/draft/2020-12/schema" );
        ("contains", `Bool true);
        (keyword, huge_nonnegative_integer);
      ]
  in
  let instance = `List [ `Int 1; `Int 2 ] in
  Alcotest.(check bool)
    "minContains above max_int rejects representable matches" false
    (is_valid (schema "minContains") instance);
  Alcotest.(check bool)
    "maxContains above max_int accepts representable matches" true
    (is_valid (schema "maxContains") instance);
  Alcotest.(check bool)
    "minContains ignores non-array instances" true
    (is_valid (schema "minContains") (`String "x"))

let () =
  Alcotest.run "draft2020-12-semantics"
    [
      ( "array",
        [
          Alcotest.test_case "prefixItems tuple" `Quick test_prefix_items_tuple;
          Alcotest.test_case "items starts after prefixItems" `Quick
            test_items_starts_after_prefix_items;
          Alcotest.test_case "unevaluatedItems sees prefixItems" `Quick
            test_unevaluated_items_sees_prefix_items;
        ] );
      ( "references",
        [
          Alcotest.test_case "$dynamicRef same resource" `Quick
            test_dynamic_ref_same_resource;
          Alcotest.test_case "$dynamicRef cross-resource scope" `Quick
            test_dynamic_ref_cross_resource_scope;
          Alcotest.test_case "$dynamicRef bookending rule" `Quick
            test_dynamic_ref_requires_dynamic_anchor_bookend;
        ] );
      ( "vocabulary",
        [
          Alcotest.test_case "no validation vocabulary" `Quick
            test_no_validation_vocabulary;
        ] );
      ( "count bounds",
        [
          Alcotest.test_case "huge min/max length" `Quick
            test_huge_min_max_length_bounds;
          Alcotest.test_case "huge min/max items" `Quick
            test_huge_min_max_items_bounds;
          Alcotest.test_case "huge min/max properties" `Quick
            test_huge_min_max_properties_bounds;
          Alcotest.test_case "huge min/max contains" `Quick
            test_huge_min_max_contains_bounds;
        ] );
    ]
