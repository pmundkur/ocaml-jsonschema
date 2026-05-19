open Jsonschema_validation

let j = Yojson.Safe.from_string

let is_valid schema instance =
  let validator = Draft2019_09.compile ~format_assertion:true schema in
  Draft2019_09.is_valid validator instance

let test_defs_ref () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "$defs": {
      "int": {"type": "integer"}
    },
    "$ref": "#/$defs/int"
  }|}
  in
  Alcotest.(check bool)
    "$defs ref accepts integer" true
    (is_valid schema (`Int 1));
  Alcotest.(check bool)
    "$defs ref rejects string" false
    (is_valid schema (`String "x"))

let test_anchor_ref () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "$defs": {
      "target": {
        "$anchor": "intTarget",
        "type": "integer"
      }
    },
    "$ref": "#intTarget"
  }|}
  in
  Alcotest.(check bool)
    "$anchor ref accepts integer" true
    (is_valid schema (`Int 1));
  Alcotest.(check bool)
    "$anchor ref rejects string" false
    (is_valid schema (`String "x"))

let test_ref_siblings_apply () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "$defs": {
      "arr": {"type": "array"}
    },
    "$ref": "#/$defs/arr",
    "maxItems": 1
  }|}
  in
  Alcotest.(check bool)
    "$ref target valid and sibling valid" true
    (is_valid schema (`List [ `Int 1 ]));
  Alcotest.(check bool)
    "$ref target valid but sibling invalid" false
    (is_valid schema (`List [ `Int 1; `Int 2 ]));
  Alcotest.(check bool)
    "$ref target invalid" false
    (is_valid schema (`String "x"))

let test_dependent_schemas () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "dependentSchemas": {
      "bar": {
        "properties": {
          "foo": {"type": "integer"},
          "bar": {"type": "integer"}
        }
      }
    }
  }|}
  in
  Alcotest.(check bool)
    "dependency absent" true
    (is_valid schema (j {|{"foo":"x"}|}));
  Alcotest.(check bool)
    "dependency present valid" true
    (is_valid schema (j {|{"foo":1,"bar":2}|}));
  Alcotest.(check bool)
    "dependency present invalid" false
    (is_valid schema (j {|{"foo":"x","bar":2}|}))

let test_contains_bounds () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "contains": {"const": 1},
    "minContains": 1,
    "maxContains": 2
  }|}
  in
  Alcotest.(check bool) "below min" false (is_valid schema (j {|[2,3]|}));
  Alcotest.(check bool) "inside bounds" true (is_valid schema (j {|[1,2,1]|}));
  Alcotest.(check bool) "above max" false (is_valid schema (j {|[1,1,1]|}))

let test_content_keywords_are_annotations () =
  Alcotest.(check bool)
    "invalid json content still valid" true
    (is_valid
       (j
          {|{
         "$schema": "https://json-schema.org/draft/2019-09/schema",
         "contentMediaType": "application/json"
       }|})
       (`String "{:}"));
  Alcotest.(check bool)
    "invalid base64 content still valid" true
    (is_valid
       (j
          {|{
         "$schema": "https://json-schema.org/draft/2019-09/schema",
         "contentEncoding": "base64"
       }|})
       (`String "not%base64"))

let test_simple_unevaluated_properties () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "properties": {
      "foo": {"type": "string"}
    },
    "unevaluatedProperties": false
  }|}
  in
  Alcotest.(check bool)
    "only evaluated property" true
    (is_valid schema (j {|{"foo":"ok"}|}));
  Alcotest.(check bool)
    "extra unevaluated property" false
    (is_valid schema (j {|{"foo":"ok","bar":"extra"}|}))

let test_simple_unevaluated_items () =
  let schema =
    j
      {|{
    "$schema": "https://json-schema.org/draft/2019-09/schema",
    "items": [
      {"type": "string"}
    ],
    "unevaluatedItems": false
  }|}
  in
  Alcotest.(check bool)
    "only evaluated item" true
    (is_valid schema (j {|["ok"]|}));
  Alcotest.(check bool)
    "extra unevaluated item" false
    (is_valid schema (j {|["ok","extra"]|}))

let () =
  Alcotest.run "draft2019-09-semantics"
    [
      ( "references",
        [
          Alcotest.test_case "$defs ref" `Quick test_defs_ref;
          Alcotest.test_case "$anchor ref" `Quick test_anchor_ref;
          Alcotest.test_case "$ref siblings apply" `Quick
            test_ref_siblings_apply;
        ] );
      ( "object",
        [
          Alcotest.test_case "dependentSchemas" `Quick test_dependent_schemas;
          Alcotest.test_case "simple unevaluatedProperties" `Quick
            test_simple_unevaluated_properties;
        ] );
      ( "array",
        [
          Alcotest.test_case "contains min/max" `Quick test_contains_bounds;
          Alcotest.test_case "simple unevaluatedItems" `Quick
            test_simple_unevaluated_items;
        ] );
      ( "content",
        [
          Alcotest.test_case "content keywords are annotations" `Quick
            test_content_keywords_are_annotations;
        ] );
    ]
