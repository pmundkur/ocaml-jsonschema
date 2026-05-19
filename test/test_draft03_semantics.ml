open Jsonschema_validation

let j = Yojson.Safe.from_string

let is_valid schema instance =
  let validator = Draft03.compile ~format_assertion:true schema in
  Draft03.is_valid validator instance

let test_type_contract () =
  let schema = j {|{"type":"string"}|} in
  Alcotest.(check bool) "string valid" true (is_valid schema (`String "ok"));
  Alcotest.(check bool) "integer invalid" false (is_valid schema (`Int 1));
  Alcotest.(check bool)
    "any accepts object" true
    (is_valid (j {|{"type":"any"}|}) (j {|{"x":1}|}));
  Alcotest.(check bool)
    "type schema branch accepts object" true
    (is_valid
       (j {|{"type":["array",{"properties":{"x":{"type":"integer"}}}]}|})
       (j {|{"x":1}|}));
  Alcotest.(check bool)
    "type schema branch rejects object" false
    (is_valid
       (j {|{"type":["array",{"properties":{"x":{"type":"integer"}}}]}|})
       (j {|{"x":"bad"}|}))

let test_divisible_by () =
  let schema = j {|{"divisibleBy":1.5}|} in
  Alcotest.(check bool) "divisible" true (is_valid schema (`Float 4.5));
  Alcotest.(check bool) "not divisible" false (is_valid schema (`Int 35))

let test_multiple_of_is_not_draft03_keyword () =
  Alcotest.(check bool)
    "multipleOf ignored" true
    (is_valid (j {|{"multipleOf":2}|}) (`Int 3))

let test_extends () =
  let schema =
    j
      {|{
    "properties": {"bar": {"type": "integer", "required": true}},
    "extends": {
      "properties": {"foo": {"type": "string", "required": true}}
    }
  }|}
  in
  Alcotest.(check bool)
    "both schemas valid" true
    (is_valid schema (j {|{"foo":"ok","bar":2}|}));
  Alcotest.(check bool)
    "base missing" false
    (is_valid schema (j {|{"foo":"ok"}|}));
  Alcotest.(check bool)
    "extends missing" false
    (is_valid schema (j {|{"bar":2}|}))

let test_disallow () =
  Alcotest.(check bool)
    "integer disallowed" false
    (is_valid (j {|{"disallow":"integer"}|}) (`Int 1));
  Alcotest.(check bool)
    "string allowed" true
    (is_valid (j {|{"disallow":"integer"}|}) (`String "ok"));
  Alcotest.(check bool)
    "schema disallowed" false
    (is_valid
       (j
          {|{"disallow":[{"type":"object","properties":{"foo":{"type":"string"}}}]}|})
       (j {|{"foo":"bar"}|}))

let test_property_required () =
  let schema =
    j
      {|{
    "properties": {
      "foo": {"required": true},
      "bar": {}
    }
  }|}
  in
  Alcotest.(check bool)
    "present required property" true
    (is_valid schema (j {|{"foo":1}|}));
  Alcotest.(check bool)
    "missing required property" false
    (is_valid schema (j {|{"bar":1}|}))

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
    "extends": [
      {"$ref": "child.json"}
    ]
  }|}
  in
  Alcotest.(check bool) "id ref valid" true (is_valid schema (`String "ok"));
  Alcotest.(check bool) "id ref invalid" false (is_valid schema (`Int 1))

let test_draft03_format_names () =
  Alcotest.(check bool)
    "host-name valid" true
    (is_valid (j {|{"format":"host-name"}|}) (`String "www.example.com"));
  Alcotest.(check bool)
    "ip-address valid" true
    (is_valid (j {|{"format":"ip-address"}|}) (`String "192.168.0.1"));
  Alcotest.(check bool)
    "color valid" true
    (is_valid (j {|{"format":"color"}|}) (`String "#C89"));
  Alcotest.(check bool)
    "newer hostname ignored" true
    (is_valid (j {|{"format":"hostname"}|}) (`String "not_a_valid_host_name"))

let test_newer_keywords_are_ignored () =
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

let () =
  Alcotest.run "draft03-semantics"
    [
      ("basic", [ Alcotest.test_case "type contract" `Quick test_type_contract ]);
      ( "numeric",
        [
          Alcotest.test_case "divisibleBy" `Quick test_divisible_by;
          Alcotest.test_case "multipleOf ignored" `Quick
            test_multiple_of_is_not_draft03_keyword;
        ] );
      ( "applicators",
        [
          Alcotest.test_case "extends" `Quick test_extends;
          Alcotest.test_case "disallow" `Quick test_disallow;
        ] );
      ( "object",
        [ Alcotest.test_case "property required" `Quick test_property_required ]
      );
      ( "id",
        [
          Alcotest.test_case "id resolves ref" `Quick
            test_id_keyword_resolves_reference;
        ] );
      ( "format",
        [
          Alcotest.test_case "Draft03 format names" `Quick
            test_draft03_format_names;
        ] );
      ( "keyword set",
        [
          Alcotest.test_case "newer keywords ignored" `Quick
            test_newer_keywords_are_ignored;
        ] );
    ]
