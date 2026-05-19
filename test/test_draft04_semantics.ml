open Jsonschema_validation

let j = Yojson.Safe.from_string

let is_valid schema instance =
  let validator = Draft04.compile ~format_assertion:true schema in
  Draft04.is_valid validator instance

let test_type_contract () =
  let schema = j {|{"type":"string"}|} in
  Alcotest.(check bool) "string valid" true (is_valid schema (`String "ok"));
  Alcotest.(check bool) "integer invalid" false (is_valid schema (`Int 1))

let test_id_keyword_resolves_reference () =
  let schema =
    j
      {|{
    "id": "http://example.com/root.json",
    "definitions": {
      "child": {
        "id": "child.json",
        "type": "string"
      }
    },
    "allOf": [
      {"$ref": "child.json"}
    ]
  }|}
  in
  Alcotest.(check bool) "id ref valid" true (is_valid schema (`String "ok"));
  Alcotest.(check bool) "id ref invalid" false (is_valid schema (`Int 1))

let test_dollar_id_is_not_draft04_id () =
  let schema =
    j
      {|{
    "$id": "http://example.com/root.json",
    "definitions": {
      "child": {
        "$id": "child.json",
        "type": "string"
      }
    },
    "$ref": "child.json"
  }|}
  in
  Alcotest.(check bool)
    "$id is ignored by Draft04" false
    (is_valid schema (`String "ok"))

let test_boolean_exclusive_maximum () =
  let schema = j {|{"maximum": 3, "exclusiveMaximum": true}|} in
  Alcotest.(check bool)
    "below maximum valid" true
    (is_valid schema (`Float 2.5));
  Alcotest.(check bool) "boundary invalid" false (is_valid schema (`Int 3))

let test_boolean_exclusive_minimum () =
  let schema = j {|{"minimum": 3, "exclusiveMinimum": true}|} in
  Alcotest.(check bool)
    "above minimum valid" true
    (is_valid schema (`Float 3.5));
  Alcotest.(check bool) "boundary invalid" false (is_valid schema (`Int 3))

let test_draft06_keywords_are_ignored () =
  Alcotest.(check bool)
    "const ignored" true
    (is_valid (j {|{"const":"expected"}|}) (`String "actual"));
  Alcotest.(check bool)
    "contains ignored" true
    (is_valid (j {|{"contains":{"type":"string"}}|}) (`List [ `Int 1 ]));
  Alcotest.(check bool)
    "propertyNames ignored" true
    (is_valid
       (j {|{"propertyNames":{"pattern":"^a$"}}|})
       (`Assoc [ ("b", `Int 1) ]))

let test_draft04_format_allowlist () =
  Alcotest.(check bool)
    "date is unknown in Draft04" true
    (is_valid (j {|{"format":"date"}|}) (`String "not-a-date"));
  Alcotest.(check bool)
    "uuid is unknown in Draft04" true
    (is_valid (j {|{"format":"uuid"}|}) (`String "not-a-uuid"));
  Alcotest.(check bool)
    "hostname uses Draft04 RFC1123 behavior" true
    (is_valid (j {|{"format":"hostname"}|}) (`String "ab--cd.example"))

let () =
  Alcotest.run "draft04-semantics"
    [
      ("basic", [ Alcotest.test_case "type contract" `Quick test_type_contract ]);
      ( "id",
        [
          Alcotest.test_case "id resolves ref" `Quick
            test_id_keyword_resolves_reference;
          Alcotest.test_case "$id ignored" `Quick
            test_dollar_id_is_not_draft04_id;
        ] );
      ( "numeric",
        [
          Alcotest.test_case "exclusiveMaximum boolean" `Quick
            test_boolean_exclusive_maximum;
          Alcotest.test_case "exclusiveMinimum boolean" `Quick
            test_boolean_exclusive_minimum;
        ] );
      ( "keyword set",
        [
          Alcotest.test_case "Draft06 keywords ignored" `Quick
            test_draft06_keywords_are_ignored;
        ] );
      ( "format",
        [
          Alcotest.test_case "Draft04 allowlist" `Quick
            test_draft04_format_allowlist;
        ] );
    ]
