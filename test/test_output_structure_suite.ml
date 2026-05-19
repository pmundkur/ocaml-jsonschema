module type Layer = Jsonschema_validation.LAYER

type draft = {
  name : string;
  output_schema_path : string;
  layer : (module Layer);
  supports_prefix_items : bool;
  supports_additional_items : bool;
  supports_recursive_ref : bool;
  supports_dynamic_ref : bool;
}

let fail_json message json =
  Alcotest.failf "%s: %s" message (Yojson.Safe.pretty_to_string json)

let assoc_field key = function
  | `Assoc fields -> List.assoc_opt key fields
  | value -> fail_json "expected object" value

let require_field key json =
  match assoc_field key json with
  | Some value -> value
  | None -> fail_json ("missing field " ^ key) json

let require_bool_field key json =
  match require_field key json with
  | `Bool value -> value
  | value -> fail_json ("field " ^ key ^ " must be bool") value

let require_string_field key json =
  match require_field key json with
  | `String value -> value
  | value -> fail_json ("field " ^ key ^ " must be string") value

let require_list_field key json =
  match require_field key json with
  | `List values -> values
  | value -> fail_json ("field " ^ key ^ " must be array") value

let assert_no_field key json =
  match assoc_field key json with
  | None -> ()
  | Some value ->
      Alcotest.failf "unexpected field %s: %s" key (Yojson.Safe.to_string value)

let output_schema_validator draft =
  let module Layer = (val draft.layer : Layer) in
  let output_schema =
    Yojson.Safe.from_file
      (Test_suite_support.resolve_repo_path draft.output_schema_path)
  in
  Layer.compile ~format_assertion:true output_schema

let assert_valid_output_schema draft output =
  let module Layer = (val draft.layer : Layer) in
  match Layer.validate (output_schema_validator draft) output with
  | [] -> ()
  | errors ->
      Alcotest.failf
        "%s output does not validate against output-schema.json:\n%s\n%s"
        draft.name
        (Yojson.Safe.pretty_to_string output)
        (String.concat "\n" (List.map Jsonschema_core.Error.to_string errors))

let evaluate draft schema instance =
  let module Layer = (val draft.layer : Layer) in
  Layer.evaluate (Layer.compile_result schema) instance

let flat_allof_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/basic-flat") );
      ( "allOf",
        `List
          [
            `Assoc [ ("type", `String "string") ];
            `Assoc [ ("type", `String "number") ];
          ] );
    ]

let anyof_schema draft =
  `Assoc
    [
      ("$id", `String ("https://example.com/" ^ draft.name ^ "/output/anyof"));
      ( "anyOf",
        `List
          [
            `Assoc [ ("type", `String "string") ];
            `Assoc [ ("type", `String "number") ];
          ] );
    ]

let oneof_zero_match_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/oneof-zero") );
      ( "oneOf",
        `List
          [
            `Assoc [ ("type", `String "string") ];
            `Assoc [ ("type", `String "number") ];
          ] );
    ]

let oneof_multi_match_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/oneof-multi") );
      ("oneOf", `List [ `Bool true; `Assoc [ ("type", `String "number") ] ]);
    ]

let not_schema draft =
  `Assoc
    [
      ("$id", `String ("https://example.com/" ^ draft.name ^ "/output/not"));
      ("not", `Assoc [ ("type", `String "number") ]);
    ]

let conditional_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/conditional") );
      ("if", `Assoc [ ("type", `String "number") ]);
      ("then", `Assoc [ ("minimum", `Int 10) ]);
      ("else", `Assoc [ ("type", `String "string") ]);
    ]

let unresolved_ref_schema draft =
  `Assoc
    [
      ("$id", `String ("https://example.com/" ^ draft.name ^ "/output/ref"));
      ("$ref", `String "#/$defs/missing");
    ]

let resolved_ref_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/resolved-ref")
      );
      ("$defs", `Assoc [ ("target", `Assoc [ ("type", `String "string") ]) ]);
      ("$ref", `String "#/$defs/target");
    ]

let unresolved_recursive_ref_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/recursive-ref")
      );
      ("$recursiveRef", `String "#/$defs/missing");
    ]

let recursive_ref_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name ^ "/output/recursive-ref-target")
      );
      ("$recursiveAnchor", `Bool true);
      ("type", `String "object");
      ( "properties",
        `Assoc [ ("child", `Assoc [ ("$recursiveRef", `String "#") ]) ] );
    ]

let unresolved_dynamic_ref_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/dynamic-ref") );
      ("$dynamicRef", `String "#/$defs/missing");
    ]

let dynamic_ref_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name ^ "/output/dynamic-ref-target")
      );
      ("$dynamicRef", `String "#target");
      ( "$defs",
        `Assoc
          [
            ( "target",
              `Assoc
                [
                  ("$dynamicAnchor", `String "target");
                  ("type", `String "string");
                ] );
          ] );
    ]

let verbose_annotation_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/annotations") );
      ("type", `String "number");
      ("readOnly", `Bool true);
    ]

let verbose_object_schema draft =
  `Assoc
    [
      ("$id", `String ("https://example.com/" ^ draft.name ^ "/output/verbose"));
      ("type", `String "object");
      ("properties", `Assoc [ ("validProp", `Bool true) ]);
      ("additionalProperties", `Bool false);
    ]

let detailed_properties_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name ^ "/output/detailed-properties")
      );
      ("properties", `Assoc [ ("name", `Assoc [ ("type", `String "string") ]) ]);
    ]

let detailed_pattern_properties_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name
         ^ "/output/detailed-pattern-properties") );
      ( "patternProperties",
        `Assoc [ ("^x", `Assoc [ ("type", `String "string") ]) ] );
    ]

let detailed_additional_properties_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name
         ^ "/output/detailed-additional-properties") );
      ("properties", `Assoc [ ("known", `Bool true) ]);
      ("additionalProperties", `Assoc [ ("type", `String "string") ]);
    ]

let verbose_items_schema draft =
  `Assoc
    [
      ( "$id",
        `String ("https://example.com/" ^ draft.name ^ "/output/verbose-items")
      );
      ("items", `Assoc [ ("type", `String "string") ]);
    ]

let verbose_prefix_items_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name ^ "/output/verbose-prefix-items")
      );
      ("prefixItems", `List [ `Assoc [ ("type", `String "string") ] ]);
    ]

let verbose_contains_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name ^ "/output/verbose-contains") );
      ("contains", `Assoc [ ("type", `String "string") ]);
    ]

let verbose_min_contains_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name ^ "/output/verbose-min-contains")
      );
      ("contains", `Assoc [ ("const", `Int 1) ]);
      ("minContains", `Int 2);
    ]

let verbose_max_contains_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name ^ "/output/verbose-max-contains")
      );
      ("contains", `Assoc [ ("const", `Int 1) ]);
      ("maxContains", `Int 1);
    ]

let verbose_additional_items_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name
         ^ "/output/verbose-additional-items") );
      ("items", `List [ `Bool true ]);
      ("additionalItems", `Bool false);
    ]

let verbose_unevaluated_items_schema draft =
  let evaluated_prefix =
    if draft.supports_prefix_items then
      [ ("prefixItems", `List [ `Bool true ]) ]
    else [ ("items", `List [ `Bool true ]) ]
  in
  `Assoc
    ([
       ( "$id",
         `String
           ("https://example.com/" ^ draft.name
          ^ "/output/verbose-unevaluated-items") );
       ("unevaluatedItems", `Assoc [ ("type", `String "string") ]);
     ]
    @ evaluated_prefix)

let verbose_dependent_schemas_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name
         ^ "/output/verbose-dependent-schemas") );
      ( "dependentSchemas",
        `Assoc
          [
            ( "trigger",
              `Assoc
                [
                  ( "properties",
                    `Assoc [ ("other", `Assoc [ ("type", `String "string") ]) ]
                  );
                ] );
          ] );
    ]

let verbose_dependencies_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name ^ "/output/verbose-dependencies")
      );
      ( "dependencies",
        `Assoc
          [
            ("a", `List [ `String "b" ]);
            ( "c",
              `Assoc
                [
                  ( "properties",
                    `Assoc [ ("d", `Assoc [ ("type", `String "string") ]) ] );
                ] );
          ] );
    ]

let verbose_property_names_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name
         ^ "/output/verbose-property-names") );
      ("propertyNames", `Assoc [ ("pattern", `String "^ok$") ]);
    ]

let verbose_unevaluated_properties_schema draft =
  `Assoc
    [
      ( "$id",
        `String
          ("https://example.com/" ^ draft.name
         ^ "/output/verbose-unevaluated-properties") );
      ("properties", `Assoc [ ("known", `Bool true) ]);
      ("unevaluatedProperties", `Assoc [ ("type", `String "string") ]);
    ]

let verbose_direct_keyword_schema draft name pairs =
  `Assoc
    (( "$id",
       `String
         ("https://example.com/" ^ draft.name ^ "/output/verbose-direct-" ^ name)
     )
    :: pairs)

let find_unit ~keyword_location units =
  List.find_opt
    (fun unit ->
      match assoc_field "keywordLocation" unit with
      | Some (`String value) -> value = keyword_location
      | _ -> false)
    units

let require_unit ~keyword_location units =
  match find_unit ~keyword_location units with
  | Some unit -> unit
  | None ->
      Alcotest.failf "missing output unit with keywordLocation %s"
        keyword_location

let find_unit_at ~keyword_location ~instance_location units =
  List.find_opt
    (fun unit ->
      match
        (assoc_field "keywordLocation" unit, assoc_field "instanceLocation" unit)
      with
      | Some (`String keyword), Some (`String instance) ->
          keyword = keyword_location && instance = instance_location
      | _ -> false)
    units

let require_unit_at ~keyword_location ~instance_location units =
  match find_unit_at ~keyword_location ~instance_location units with
  | Some unit -> unit
  | None ->
      Alcotest.failf
        "missing output unit with keywordLocation %s and instanceLocation %s"
        keyword_location instance_location

let absolute_location draft schema_name keyword_location =
  Uri.to_string
    (Uri.with_fragment
       (Uri.of_string
          ("https://example.com/" ^ draft.name ^ "/output/" ^ schema_name))
       (Some keyword_location))

let test_flag_output_schema draft () =
  let result =
    evaluate draft (`Assoc [ ("type", `String "string") ]) (`Int 1)
  in
  let output = result.output Jsonschema_validation.Flag in
  assert_valid_output_schema draft output;
  Alcotest.(check bool) "valid" false (require_bool_field "valid" output);
  assert_no_field "errors" output;
  assert_no_field "annotations" output;
  assert_no_field "keywordLocation" output;
  assert_no_field "instanceLocation" output

let test_basic_errors_are_flat draft () =
  let result = evaluate draft (flat_allof_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "flat error count" 3 (List.length errors);
  List.iter
    (fun unit ->
      assert_no_field "errors" unit;
      assert_no_field "annotations" unit)
    errors;
  ignore (require_unit ~keyword_location:"/allOf" errors);
  ignore (require_unit ~keyword_location:"/allOf/0/type" errors);
  ignore (require_unit ~keyword_location:"/allOf/1/type" errors)

let test_detailed_errors_are_hierarchical draft () =
  let result = evaluate draft (flat_allof_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "root error count" 1 (List.length errors);
  let allof = require_unit ~keyword_location:"/allOf" errors in
  let nested = require_list_field "errors" allof in
  Alcotest.(check int) "nested error count" 2 (List.length nested);
  ignore (require_unit ~keyword_location:"/allOf/0/type" nested);
  ignore (require_unit ~keyword_location:"/allOf/1/type" nested)

let test_basic_anyof_errors_are_flat draft () =
  let result = evaluate draft (anyof_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "flat anyOf error count" 3 (List.length errors);
  List.iter
    (fun unit ->
      assert_no_field "errors" unit;
      assert_no_field "annotations" unit)
    errors;
  ignore (require_unit ~keyword_location:"/anyOf" errors);
  ignore (require_unit ~keyword_location:"/anyOf/0/type" errors);
  ignore (require_unit ~keyword_location:"/anyOf/1/type" errors)

let test_detailed_anyof_errors_are_hierarchical draft () =
  let result = evaluate draft (anyof_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "root anyOf error count" 1 (List.length errors);
  let anyof = require_unit ~keyword_location:"/anyOf" errors in
  let nested = require_list_field "errors" anyof in
  Alcotest.(check int) "nested anyOf error count" 2 (List.length nested);
  ignore (require_unit ~keyword_location:"/anyOf/0/type" nested);
  ignore (require_unit ~keyword_location:"/anyOf/1/type" nested)

let test_basic_oneof_zero_errors_are_flat draft () =
  let result = evaluate draft (oneof_zero_match_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int)
    "flat oneOf zero-match error count" 3 (List.length errors);
  ignore (require_unit ~keyword_location:"/oneOf" errors);
  ignore (require_unit ~keyword_location:"/oneOf/0/type" errors);
  ignore (require_unit ~keyword_location:"/oneOf/1/type" errors)

let test_detailed_oneof_zero_errors_are_hierarchical draft () =
  let result = evaluate draft (oneof_zero_match_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int)
    "root oneOf zero-match error count" 1 (List.length errors);
  let oneof = require_unit ~keyword_location:"/oneOf" errors in
  let nested = require_list_field "errors" oneof in
  Alcotest.(check int)
    "nested oneOf zero-match error count" 2 (List.length nested);
  ignore (require_unit ~keyword_location:"/oneOf/0/type" nested);
  ignore (require_unit ~keyword_location:"/oneOf/1/type" nested)

let test_basic_oneof_multi_match_has_keyword_error draft () =
  let result = evaluate draft (oneof_multi_match_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int)
    "flat oneOf multi-match error count" 1 (List.length errors);
  let oneof = require_unit ~keyword_location:"/oneOf" errors in
  Alcotest.(check string)
    "oneOf multi-match absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/oneof-multi#/oneOf")
    (require_string_field "absoluteKeywordLocation" oneof)

let test_not_error_is_keyword_unit draft () =
  let result = evaluate draft (not_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "not error count" 1 (List.length errors);
  let not_unit = require_unit ~keyword_location:"/not" errors in
  Alcotest.(check string)
    "not absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/not#/not")
    (require_string_field "absoluteKeywordLocation" not_unit)

let test_conditional_then_error_uses_selected_branch draft () =
  let result = evaluate draft (conditional_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "then branch error count" 1 (List.length errors);
  let then_error = require_unit ~keyword_location:"/then/minimum" errors in
  Alcotest.(check string)
    "then absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/conditional#/then/minimum")
    (require_string_field "absoluteKeywordLocation" then_error)

let test_conditional_else_error_uses_selected_branch draft () =
  let result = evaluate draft (conditional_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "else branch error count" 1 (List.length errors);
  let else_error = require_unit ~keyword_location:"/else/type" errors in
  Alcotest.(check string)
    "else absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/conditional#/else/type")
    (require_string_field "absoluteKeywordLocation" else_error)

let test_detailed_conditional_then_error_uses_selected_branch draft () =
  let result = evaluate draft (conditional_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "detailed then branch error count" 1 (List.length errors);
  let then_error = require_unit ~keyword_location:"/then/minimum" errors in
  Alcotest.(check string)
    "detailed then absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/conditional#/then/minimum")
    (require_string_field "absoluteKeywordLocation" then_error);
  assert_no_field "errors" then_error

let test_detailed_conditional_else_error_uses_selected_branch draft () =
  let result = evaluate draft (conditional_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int) "detailed else branch error count" 1 (List.length errors);
  let else_error = require_unit ~keyword_location:"/else/type" errors in
  Alcotest.(check string)
    "detailed else absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/conditional#/else/type")
    (require_string_field "absoluteKeywordLocation" else_error);
  assert_no_field "errors" else_error

let test_ref_error_has_absolute_keyword_location draft () =
  let result = evaluate draft (unresolved_ref_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let ref_error = require_unit ~keyword_location:"/$ref" errors in
  Alcotest.(check string)
    "absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/ref#/$ref")
    (require_string_field "absoluteKeywordLocation" ref_error)

let test_resolved_ref_error_has_target_absolute_keyword_location draft () =
  let result = evaluate draft (resolved_ref_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let target_error =
    require_unit ~keyword_location:"/$defs/target/type" errors
  in
  Alcotest.(check string)
    "resolved ref target absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name
   ^ "/output/resolved-ref#/$defs/target/type")
    (require_string_field "absoluteKeywordLocation" target_error)

let test_detailed_resolved_ref_error_has_target_absolute_keyword_location draft
    () =
  let result = evaluate draft (resolved_ref_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int)
    "detailed resolved ref target error count" 1 (List.length errors);
  let target_error =
    require_unit ~keyword_location:"/$defs/target/type" errors
  in
  Alcotest.(check string)
    "detailed resolved ref target absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name
   ^ "/output/resolved-ref#/$defs/target/type")
    (require_string_field "absoluteKeywordLocation" target_error)

let test_recursive_ref_error_has_absolute_keyword_location draft () =
  let result =
    evaluate draft (unresolved_recursive_ref_schema draft) (`Int 1)
  in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let ref_error = require_unit ~keyword_location:"/$recursiveRef" errors in
  Alcotest.(check string)
    "recursiveRef absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name
   ^ "/output/recursive-ref#/$recursiveRef")
    (require_string_field "absoluteKeywordLocation" ref_error)

let test_detailed_recursive_ref_target_error_has_absolute_keyword_location draft
    () =
  let result =
    evaluate draft (recursive_ref_schema draft) (`Assoc [ ("child", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int)
    "detailed recursiveRef target error count" 1 (List.length errors);
  let target_error = require_unit ~keyword_location:"/type" errors in
  Alcotest.(check string)
    "detailed recursiveRef target instanceLocation" "/child"
    (require_string_field "instanceLocation" target_error);
  Alcotest.(check string)
    "detailed recursiveRef target absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/recursive-ref-target#/type")
    (require_string_field "absoluteKeywordLocation" target_error)

let test_dynamic_ref_error_has_absolute_keyword_location draft () =
  let result = evaluate draft (unresolved_dynamic_ref_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Basic in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let ref_error = require_unit ~keyword_location:"/$dynamicRef" errors in
  Alcotest.(check string)
    "dynamicRef absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/dynamic-ref#/$dynamicRef")
    (require_string_field "absoluteKeywordLocation" ref_error)

let test_detailed_dynamic_ref_target_error_has_absolute_keyword_location draft
    () =
  let result = evaluate draft (dynamic_ref_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  Alcotest.(check int)
    "detailed dynamicRef target error count" 1 (List.length errors);
  let target_error =
    require_unit ~keyword_location:"/$defs/target/type" errors
  in
  Alcotest.(check string)
    "detailed dynamicRef target absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name
   ^ "/output/dynamic-ref-target#/$defs/target/type")
    (require_string_field "absoluteKeywordLocation" target_error)

let test_detailed_properties_are_hierarchical draft () =
  let result =
    evaluate draft
      (detailed_properties_schema draft)
      (`Assoc [ ("name", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let properties = require_unit ~keyword_location:"/properties" errors in
  Alcotest.(check bool)
    "properties valid" false
    (require_bool_field "valid" properties);
  let nested = require_list_field "errors" properties in
  let type_error =
    require_unit_at ~keyword_location:"/properties/name/type"
      ~instance_location:"/name" nested
  in
  Alcotest.(check string)
    "properties absoluteKeywordLocation"
    (absolute_location draft "detailed-properties" "/properties/name/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_detailed_pattern_properties_are_hierarchical draft () =
  let result =
    evaluate draft
      (detailed_pattern_properties_schema draft)
      (`Assoc [ ("xray", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let pattern_properties =
    require_unit ~keyword_location:"/patternProperties" errors
  in
  Alcotest.(check bool)
    "patternProperties valid" false
    (require_bool_field "valid" pattern_properties);
  let nested = require_list_field "errors" pattern_properties in
  let type_error =
    require_unit_at ~keyword_location:"/patternProperties/^x/type"
      ~instance_location:"/xray" nested
  in
  Alcotest.(check string)
    "patternProperties absoluteKeywordLocation"
    (absolute_location draft "detailed-pattern-properties"
       "/patternProperties/^x/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_detailed_additional_properties_are_hierarchical draft () =
  let result =
    evaluate draft
      (detailed_additional_properties_schema draft)
      (`Assoc [ ("known", `Int 0); ("extra", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let additional =
    require_unit ~keyword_location:"/additionalProperties" errors
  in
  Alcotest.(check bool)
    "additionalProperties valid" false
    (require_bool_field "valid" additional);
  let nested = require_list_field "errors" additional in
  let type_error =
    require_unit_at ~keyword_location:"/additionalProperties/type"
      ~instance_location:"/extra" nested
  in
  Alcotest.(check string)
    "additionalProperties absoluteKeywordLocation"
    (absolute_location draft "detailed-additional-properties"
       "/additionalProperties/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_detailed_items_are_hierarchical draft () =
  let result =
    evaluate draft (verbose_items_schema draft) (`List [ `String "ok"; `Int 1 ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let items = require_unit ~keyword_location:"/items" errors in
  Alcotest.(check bool) "items valid" false (require_bool_field "valid" items);
  let nested = require_list_field "errors" items in
  let type_error =
    require_unit_at ~keyword_location:"/items/type" ~instance_location:"/1"
      nested
  in
  Alcotest.(check string)
    "items absoluteKeywordLocation"
    (absolute_location draft "verbose-items" "/items/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_detailed_prefix_items_are_hierarchical draft () =
  let result =
    evaluate draft (verbose_prefix_items_schema draft) (`List [ `Int 1 ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let prefix_items = require_unit ~keyword_location:"/prefixItems" errors in
  Alcotest.(check bool)
    "prefixItems valid" false
    (require_bool_field "valid" prefix_items);
  let nested = require_list_field "errors" prefix_items in
  let type_error =
    require_unit_at ~keyword_location:"/prefixItems/0/type"
      ~instance_location:"/0" nested
  in
  Alcotest.(check string)
    "prefixItems absoluteKeywordLocation"
    (absolute_location draft "verbose-prefix-items" "/prefixItems/0/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_detailed_contains_is_hierarchical draft () =
  let result =
    evaluate draft (verbose_contains_schema draft) (`List [ `Int 1; `Int 2 ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let contains = require_unit ~keyword_location:"/contains" errors in
  Alcotest.(check bool)
    "contains valid" false
    (require_bool_field "valid" contains);
  let nested = require_list_field "errors" contains in
  ignore
    (require_unit_at ~keyword_location:"/contains/type" ~instance_location:"/0"
       nested);
  ignore
    (require_unit_at ~keyword_location:"/contains/type" ~instance_location:"/1"
       nested)

let test_detailed_unevaluated_items_are_hierarchical draft () =
  let result =
    evaluate draft
      (verbose_unevaluated_items_schema draft)
      (`List [ `String "covered"; `Int 1 ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let unevaluated = require_unit ~keyword_location:"/unevaluatedItems" errors in
  Alcotest.(check bool)
    "unevaluatedItems valid" false
    (require_bool_field "valid" unevaluated);
  let nested = require_list_field "errors" unevaluated in
  let type_error =
    require_unit_at ~keyword_location:"/unevaluatedItems/type"
      ~instance_location:"/1" nested
  in
  Alcotest.(check string)
    "unevaluatedItems absoluteKeywordLocation"
    (absolute_location draft "verbose-unevaluated-items"
       "/unevaluatedItems/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_detailed_dependent_schemas_are_hierarchical draft () =
  let instance = `Assoc [ ("trigger", `Bool true); ("other", `Int 1) ] in
  let result =
    evaluate draft (verbose_dependent_schemas_schema draft) instance
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let dependent = require_unit ~keyword_location:"/dependentSchemas" errors in
  Alcotest.(check bool)
    "dependentSchemas valid" false
    (require_bool_field "valid" dependent);
  let nested = require_list_field "errors" dependent in
  let properties =
    require_unit ~keyword_location:"/dependentSchemas/trigger/properties" nested
  in
  let property_errors = require_list_field "errors" properties in
  let type_error =
    require_unit_at
      ~keyword_location:"/dependentSchemas/trigger/properties/other/type"
      ~instance_location:"/other" property_errors
  in
  Alcotest.(check string)
    "dependentSchemas absoluteKeywordLocation"
    (absolute_location draft "verbose-dependent-schemas"
       "/dependentSchemas/trigger/properties/other/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_detailed_property_names_are_hierarchical draft () =
  let result =
    evaluate draft
      (verbose_property_names_schema draft)
      (`Assoc [ ("bad", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let property_names = require_unit ~keyword_location:"/propertyNames" errors in
  Alcotest.(check bool)
    "propertyNames valid" false
    (require_bool_field "valid" property_names);
  let nested = require_list_field "errors" property_names in
  let pattern =
    require_unit_at ~keyword_location:"/propertyNames/pattern"
      ~instance_location:"/bad" nested
  in
  Alcotest.(check string)
    "propertyNames absoluteKeywordLocation"
    (absolute_location draft "verbose-property-names" "/propertyNames/pattern")
    (require_string_field "absoluteKeywordLocation" pattern)

let test_detailed_unevaluated_properties_are_hierarchical draft () =
  let result =
    evaluate draft
      (verbose_unevaluated_properties_schema draft)
      (`Assoc [ ("known", `Int 0); ("extra", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Detailed in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let unevaluated =
    require_unit ~keyword_location:"/unevaluatedProperties" errors
  in
  Alcotest.(check bool)
    "unevaluatedProperties valid" false
    (require_bool_field "valid" unevaluated);
  let nested = require_list_field "errors" unevaluated in
  let type_error =
    require_unit_at ~keyword_location:"/unevaluatedProperties/type"
      ~instance_location:"/extra" nested
  in
  Alcotest.(check string)
    "unevaluatedProperties absoluteKeywordLocation"
    (absolute_location draft "verbose-unevaluated-properties"
       "/unevaluatedProperties/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_verbose_valid_annotations_are_hierarchical draft () =
  let result = evaluate draft (verbose_annotation_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let annotations = require_list_field "annotations" output in
  let type_unit = require_unit ~keyword_location:"/type" annotations in
  Alcotest.(check bool) "type valid" true (require_bool_field "valid" type_unit);
  let read_only = require_unit ~keyword_location:"/readOnly" annotations in
  Alcotest.(check bool)
    "readOnly valid" true
    (require_bool_field "valid" read_only);
  Alcotest.(check bool)
    "readOnly annotation" true
    (require_bool_field "annotation" read_only);
  Alcotest.(check string)
    "readOnly absoluteKeywordLocation"
    ("https://example.com/" ^ draft.name ^ "/output/annotations#/readOnly")
    (require_string_field "absoluteKeywordLocation" read_only)

let test_verbose_includes_successful_keyword_nodes draft () =
  let instance =
    `Assoc [ ("validProp", `Int 5); ("disallowedProp", `String "value") ]
  in
  let result = evaluate draft (verbose_object_schema draft) instance in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let type_unit = require_unit ~keyword_location:"/type" errors in
  Alcotest.(check bool) "type valid" true (require_bool_field "valid" type_unit);
  let properties_unit = require_unit ~keyword_location:"/properties" errors in
  Alcotest.(check bool)
    "properties valid" true
    (require_bool_field "valid" properties_unit);
  let additional =
    require_unit ~keyword_location:"/additionalProperties" errors
  in
  Alcotest.(check bool)
    "additionalProperties valid" false
    (require_bool_field "valid" additional);
  Alcotest.(check string)
    "additionalProperties instance" ""
    (require_string_field "instanceLocation" additional);
  let nested = require_list_field "errors" additional in
  Alcotest.(check int)
    "additionalProperties nested count" 1 (List.length nested);
  let leaf = List.hd nested in
  Alcotest.(check string)
    "leaf keywordLocation" "/additionalProperties"
    (require_string_field "keywordLocation" leaf);
  Alcotest.(check string)
    "leaf instanceLocation" "/disallowedProp"
    (require_string_field "instanceLocation" leaf)

let test_verbose_allof_errors_are_hierarchical draft () =
  let result = evaluate draft (flat_allof_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let allof = require_unit ~keyword_location:"/allOf" errors in
  Alcotest.(check bool) "allOf valid" false (require_bool_field "valid" allof);
  Alcotest.(check string)
    "allOf instanceLocation" ""
    (require_string_field "instanceLocation" allof);
  let nested = require_list_field "errors" allof in
  Alcotest.(check int) "verbose allOf nested count" 2 (List.length nested);
  let first = require_unit ~keyword_location:"/allOf/0/type" nested in
  Alcotest.(check bool)
    "first type valid" false
    (require_bool_field "valid" first);
  Alcotest.(check string)
    "first type absoluteKeywordLocation"
    (absolute_location draft "basic-flat" "/allOf/0/type")
    (require_string_field "absoluteKeywordLocation" first);
  let second = require_unit ~keyword_location:"/allOf/1/type" nested in
  Alcotest.(check bool)
    "second type valid" false
    (require_bool_field "valid" second);
  Alcotest.(check string)
    "second type absoluteKeywordLocation"
    (absolute_location draft "basic-flat" "/allOf/1/type")
    (require_string_field "absoluteKeywordLocation" second)

let test_verbose_anyof_errors_are_hierarchical draft () =
  let result = evaluate draft (anyof_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let anyof = require_unit ~keyword_location:"/anyOf" errors in
  Alcotest.(check bool) "anyOf valid" false (require_bool_field "valid" anyof);
  let nested = require_list_field "errors" anyof in
  Alcotest.(check int) "verbose anyOf nested count" 2 (List.length nested);
  ignore (require_unit ~keyword_location:"/anyOf/0/type" nested);
  ignore (require_unit ~keyword_location:"/anyOf/1/type" nested)

let test_verbose_oneof_zero_errors_are_hierarchical draft () =
  let result = evaluate draft (oneof_zero_match_schema draft) (`Bool true) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let oneof = require_unit ~keyword_location:"/oneOf" errors in
  Alcotest.(check bool) "oneOf valid" false (require_bool_field "valid" oneof);
  let nested = require_list_field "errors" oneof in
  Alcotest.(check int) "verbose oneOf nested count" 2 (List.length nested);
  ignore (require_unit ~keyword_location:"/oneOf/0/type" nested);
  ignore (require_unit ~keyword_location:"/oneOf/1/type" nested)

let test_verbose_oneof_multi_match_has_keyword_unit draft () =
  let result = evaluate draft (oneof_multi_match_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let oneof = require_unit ~keyword_location:"/oneOf" errors in
  Alcotest.(check bool)
    "oneOf multi-match valid" false
    (require_bool_field "valid" oneof);
  let nested = require_list_field "errors" oneof in
  let type_unit = require_unit ~keyword_location:"/oneOf/1/type" nested in
  Alcotest.(check bool)
    "matching child stays valid" true
    (require_bool_field "valid" type_unit)

let test_verbose_not_error_is_hierarchical draft () =
  let result = evaluate draft (not_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let not_unit = require_unit ~keyword_location:"/not" errors in
  Alcotest.(check bool) "not valid" false (require_bool_field "valid" not_unit);
  let nested = require_list_field "errors" not_unit in
  let type_unit = require_unit ~keyword_location:"/not/type" nested in
  Alcotest.(check bool)
    "not child type valid" true
    (require_bool_field "valid" type_unit)

let test_verbose_resolved_ref_keeps_ref_node_and_target_error draft () =
  let result = evaluate draft (resolved_ref_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let ref_unit = require_unit ~keyword_location:"/$ref" errors in
  Alcotest.(check bool) "$ref valid" false (require_bool_field "valid" ref_unit);
  Alcotest.(check string)
    "$ref absoluteKeywordLocation"
    (absolute_location draft "resolved-ref" "/$ref")
    (require_string_field "absoluteKeywordLocation" ref_unit);
  let nested = require_list_field "errors" ref_unit in
  Alcotest.(check int) "resolved ref nested count" 1 (List.length nested);
  let target = require_unit ~keyword_location:"/$defs/target/type" nested in
  Alcotest.(check bool)
    "target type valid" false
    (require_bool_field "valid" target);
  Alcotest.(check string)
    "target absoluteKeywordLocation"
    (absolute_location draft "resolved-ref" "/$defs/target/type")
    (require_string_field "absoluteKeywordLocation" target)

let test_verbose_conditional_selected_branch_is_hierarchical draft () =
  let result = evaluate draft (conditional_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let if_unit = require_unit ~keyword_location:"/if" errors in
  Alcotest.(check bool) "if selected" true (require_bool_field "valid" if_unit);
  let then_unit = require_unit ~keyword_location:"/then" errors in
  Alcotest.(check bool)
    "then valid" false
    (require_bool_field "valid" then_unit);
  let nested = require_list_field "errors" then_unit in
  Alcotest.(check int) "then nested count" 1 (List.length nested);
  let minimum = require_unit ~keyword_location:"/then/minimum" nested in
  Alcotest.(check bool)
    "minimum valid" false
    (require_bool_field "valid" minimum);
  Alcotest.(check string)
    "minimum absoluteKeywordLocation"
    (absolute_location draft "conditional" "/then/minimum")
    (require_string_field "absoluteKeywordLocation" minimum)

let test_verbose_items_are_hierarchical draft () =
  let result =
    evaluate draft (verbose_items_schema draft) (`List [ `String "ok"; `Int 1 ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let items = require_unit ~keyword_location:"/items" errors in
  Alcotest.(check bool) "items valid" false (require_bool_field "valid" items);
  let nested = require_list_field "errors" items in
  let type_error =
    require_unit_at ~keyword_location:"/items/type" ~instance_location:"/1"
      nested
  in
  Alcotest.(check bool)
    "items type valid" false
    (require_bool_field "valid" type_error);
  Alcotest.(check string)
    "items type absoluteKeywordLocation"
    (absolute_location draft "verbose-items" "/items/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_verbose_pattern_properties_are_hierarchical draft () =
  let result =
    evaluate draft
      (detailed_pattern_properties_schema draft)
      (`Assoc [ ("xray", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let pattern_properties =
    require_unit ~keyword_location:"/patternProperties" errors
  in
  Alcotest.(check bool)
    "patternProperties valid" false
    (require_bool_field "valid" pattern_properties);
  let nested = require_list_field "errors" pattern_properties in
  let type_error =
    require_unit_at ~keyword_location:"/patternProperties/^x/type"
      ~instance_location:"/xray" nested
  in
  Alcotest.(check string)
    "patternProperties absoluteKeywordLocation"
    (absolute_location draft "detailed-pattern-properties"
       "/patternProperties/^x/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_verbose_prefix_items_are_hierarchical draft () =
  let result =
    evaluate draft (verbose_prefix_items_schema draft) (`List [ `Int 1 ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let prefix_items = require_unit ~keyword_location:"/prefixItems" errors in
  Alcotest.(check bool)
    "prefixItems valid" false
    (require_bool_field "valid" prefix_items);
  let nested = require_list_field "errors" prefix_items in
  let type_error =
    require_unit_at ~keyword_location:"/prefixItems/0/type"
      ~instance_location:"/0" nested
  in
  Alcotest.(check bool)
    "prefixItems type valid" false
    (require_bool_field "valid" type_error);
  Alcotest.(check string)
    "prefixItems type absoluteKeywordLocation"
    (absolute_location draft "verbose-prefix-items" "/prefixItems/0/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_verbose_contains_is_hierarchical draft () =
  let result =
    evaluate draft (verbose_contains_schema draft) (`List [ `Int 1; `Int 2 ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let contains = require_unit ~keyword_location:"/contains" errors in
  Alcotest.(check bool)
    "contains valid" false
    (require_bool_field "valid" contains);
  let nested = require_list_field "errors" contains in
  ignore
    (require_unit_at ~keyword_location:"/contains/type" ~instance_location:"/0"
       nested);
  ignore
    (require_unit_at ~keyword_location:"/contains/type" ~instance_location:"/1"
       nested)

let test_verbose_contains_bounds_are_modifier_units draft () =
  let check schema_name schema instance keyword_location =
    let result = evaluate draft schema instance in
    let output = result.output Jsonschema_validation.Verbose in
    assert_valid_output_schema draft output;
    let errors = require_list_field "errors" output in
    let contains = require_unit ~keyword_location:"/contains" errors in
    Alcotest.(check bool)
      (schema_name ^ " contains valid")
      true
      (require_bool_field "valid" contains);
    let modifier = require_unit ~keyword_location errors in
    Alcotest.(check bool)
      (schema_name ^ " modifier valid")
      false
      (require_bool_field "valid" modifier);
    Alcotest.(check string)
      (schema_name ^ " absoluteKeywordLocation")
      (absolute_location draft schema_name keyword_location)
      (require_string_field "absoluteKeywordLocation" modifier)
  in
  check "verbose-min-contains"
    (verbose_min_contains_schema draft)
    (`List [ `Int 1; `Int 2 ])
    "/minContains";
  check "verbose-max-contains"
    (verbose_max_contains_schema draft)
    (`List [ `Int 1; `Int 1 ])
    "/maxContains"

let test_verbose_additional_items_are_hierarchical draft () =
  let result =
    evaluate draft
      (verbose_additional_items_schema draft)
      (`List [ `Bool true; `Bool false ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let additional = require_unit ~keyword_location:"/additionalItems" errors in
  Alcotest.(check bool)
    "additionalItems valid" false
    (require_bool_field "valid" additional);
  let nested = require_list_field "errors" additional in
  let extra =
    require_unit_at ~keyword_location:"/additionalItems" ~instance_location:"/1"
      nested
  in
  Alcotest.(check string)
    "additionalItems absoluteKeywordLocation"
    (absolute_location draft "verbose-additional-items" "/additionalItems")
    (require_string_field "absoluteKeywordLocation" extra)

let test_verbose_unevaluated_items_are_hierarchical draft () =
  let result =
    evaluate draft
      (verbose_unevaluated_items_schema draft)
      (`List [ `String "covered"; `Int 1 ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let unevaluated = require_unit ~keyword_location:"/unevaluatedItems" errors in
  Alcotest.(check bool)
    "unevaluatedItems valid" false
    (require_bool_field "valid" unevaluated);
  let nested = require_list_field "errors" unevaluated in
  let type_error =
    require_unit_at ~keyword_location:"/unevaluatedItems/type"
      ~instance_location:"/1" nested
  in
  Alcotest.(check string)
    "unevaluatedItems absoluteKeywordLocation"
    (absolute_location draft "verbose-unevaluated-items"
       "/unevaluatedItems/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_verbose_dependent_schemas_are_hierarchical draft () =
  let instance = `Assoc [ ("trigger", `Bool true); ("other", `Int 1) ] in
  let result =
    evaluate draft (verbose_dependent_schemas_schema draft) instance
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let dependent = require_unit ~keyword_location:"/dependentSchemas" errors in
  Alcotest.(check bool)
    "dependentSchemas valid" false
    (require_bool_field "valid" dependent);
  let dependent_nested = require_list_field "errors" dependent in
  let properties =
    require_unit ~keyword_location:"/dependentSchemas/trigger/properties"
      dependent_nested
  in
  let property_nested = require_list_field "errors" properties in
  let type_error =
    require_unit_at
      ~keyword_location:"/dependentSchemas/trigger/properties/other/type"
      ~instance_location:"/other" property_nested
  in
  Alcotest.(check string)
    "dependentSchemas absoluteKeywordLocation"
    (absolute_location draft "verbose-dependent-schemas"
       "/dependentSchemas/trigger/properties/other/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_verbose_dependencies_are_hierarchical draft () =
  let result =
    evaluate draft
      (verbose_dependencies_schema draft)
      (`Assoc [ ("a", `Bool true); ("c", `Bool true); ("d", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let dependencies = require_unit ~keyword_location:"/dependencies" errors in
  Alcotest.(check bool)
    "dependencies valid" false
    (require_bool_field "valid" dependencies);
  let nested = require_list_field "errors" dependencies in
  ignore
    (require_unit_at ~keyword_location:"/dependencies" ~instance_location:""
       nested);
  let properties =
    require_unit ~keyword_location:"/dependencies/c/properties" nested
  in
  let property_nested = require_list_field "errors" properties in
  let type_error =
    require_unit_at ~keyword_location:"/dependencies/c/properties/d/type"
      ~instance_location:"/d" property_nested
  in
  Alcotest.(check string)
    "dependencies absoluteKeywordLocation"
    (absolute_location draft "verbose-dependencies"
       "/dependencies/c/properties/d/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_verbose_property_names_are_hierarchical draft () =
  let result =
    evaluate draft
      (verbose_property_names_schema draft)
      (`Assoc [ ("bad", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let property_names = require_unit ~keyword_location:"/propertyNames" errors in
  Alcotest.(check bool)
    "propertyNames valid" false
    (require_bool_field "valid" property_names);
  let nested = require_list_field "errors" property_names in
  let pattern =
    require_unit_at ~keyword_location:"/propertyNames/pattern"
      ~instance_location:"/bad" nested
  in
  Alcotest.(check string)
    "propertyNames absoluteKeywordLocation"
    (absolute_location draft "verbose-property-names" "/propertyNames/pattern")
    (require_string_field "absoluteKeywordLocation" pattern)

let test_verbose_unevaluated_properties_are_hierarchical draft () =
  let result =
    evaluate draft
      (verbose_unevaluated_properties_schema draft)
      (`Assoc [ ("known", `Int 0); ("extra", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let unevaluated =
    require_unit ~keyword_location:"/unevaluatedProperties" errors
  in
  Alcotest.(check bool)
    "unevaluatedProperties valid" false
    (require_bool_field "valid" unevaluated);
  let nested = require_list_field "errors" unevaluated in
  let type_error =
    require_unit_at ~keyword_location:"/unevaluatedProperties/type"
      ~instance_location:"/extra" nested
  in
  Alcotest.(check string)
    "unevaluatedProperties absoluteKeywordLocation"
    (absolute_location draft "verbose-unevaluated-properties"
       "/unevaluatedProperties/type")
    (require_string_field "absoluteKeywordLocation" type_error)

let test_verbose_direct_assertion_keywords_are_output_units draft () =
  let cases =
    [
      ("type", [ ("type", `String "string") ], `Int 1, "/type", false);
      ("enum", [ ("enum", `List [ `String "x" ]) ], `String "y", "/enum", false);
      ("const", [ ("const", `String "x") ], `String "y", "/const", false);
      ("multipleOf", [ ("multipleOf", `Int 2) ], `Int 3, "/multipleOf", false);
      ("maximum", [ ("maximum", `Int 5) ], `Int 6, "/maximum", false);
      ( "exclusiveMaximum",
        [ ("exclusiveMaximum", `Int 5) ],
        `Int 5,
        "/exclusiveMaximum",
        false );
      ("minimum", [ ("minimum", `Int 5) ], `Int 4, "/minimum", false);
      ( "exclusiveMinimum",
        [ ("exclusiveMinimum", `Int 5) ],
        `Int 5,
        "/exclusiveMinimum",
        false );
      ("maxLength", [ ("maxLength", `Int 1) ], `String "xx", "/maxLength", false);
      ("minLength", [ ("minLength", `Int 2) ], `String "x", "/minLength", false);
      ("pattern", [ ("pattern", `String "^a$") ], `String "b", "/pattern", false);
      ( "maxItems",
        [ ("maxItems", `Int 1) ],
        `List [ `Int 1; `Int 2 ],
        "/maxItems",
        false );
      ( "minItems",
        [ ("minItems", `Int 2) ],
        `List [ `Int 1 ],
        "/minItems",
        false );
      ( "uniqueItems",
        [ ("uniqueItems", `Bool true) ],
        `List [ `Int 1; `Int 1 ],
        "/uniqueItems",
        false );
      ( "maxProperties",
        [ ("maxProperties", `Int 1) ],
        `Assoc [ ("a", `Bool true); ("b", `Bool true) ],
        "/maxProperties",
        false );
      ( "minProperties",
        [ ("minProperties", `Int 2) ],
        `Assoc [ ("a", `Bool true) ],
        "/minProperties",
        false );
      ( "required",
        [ ("required", `List [ `String "missing" ]) ],
        `Assoc [],
        "/required",
        false );
      ( "dependentRequired",
        [ ("dependentRequired", `Assoc [ ("a", `List [ `String "b" ]) ]) ],
        `Assoc [ ("a", `Bool true) ],
        "/dependentRequired",
        false );
      ( "format",
        [ ("format", `String "date-time") ],
        `String "2020-01-01T00:00:00Z",
        "/format",
        true );
    ]
  in
  List.iter
    (fun (name, pairs, instance, keyword_location, expected_valid) ->
      let result =
        evaluate draft (verbose_direct_keyword_schema draft name pairs) instance
      in
      let output = result.output Jsonschema_validation.Verbose in
      assert_valid_output_schema draft output;
      let units =
        if require_bool_field "valid" output then
          require_list_field "annotations" output
        else require_list_field "errors" output
      in
      let unit = require_unit ~keyword_location units in
      Alcotest.(check bool)
        (name ^ " verbose valid") expected_valid
        (require_bool_field "valid" unit);
      Alcotest.(check string)
        (name ^ " absoluteKeywordLocation")
        (absolute_location draft ("verbose-direct-" ^ name) keyword_location)
        (require_string_field "absoluteKeywordLocation" unit))
    cases

let test_verbose_recursive_ref_keeps_ref_node_and_target_error draft () =
  let result =
    evaluate draft (recursive_ref_schema draft) (`Assoc [ ("child", `Int 1) ])
  in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let properties = require_unit ~keyword_location:"/properties" errors in
  let property_nested = require_list_field "errors" properties in
  let ref_unit =
    require_unit ~keyword_location:"/properties/child/$recursiveRef"
      property_nested
  in
  Alcotest.(check bool)
    "$recursiveRef valid" false
    (require_bool_field "valid" ref_unit);
  let ref_nested = require_list_field "errors" ref_unit in
  let target =
    require_unit_at ~keyword_location:"/type" ~instance_location:"/child"
      ref_nested
  in
  Alcotest.(check string)
    "recursiveRef target absoluteKeywordLocation"
    (absolute_location draft "recursive-ref-target" "/type")
    (require_string_field "absoluteKeywordLocation" target)

let test_verbose_dynamic_ref_keeps_ref_node_and_target_error draft () =
  let result = evaluate draft (dynamic_ref_schema draft) (`Int 1) in
  let output = result.output Jsonschema_validation.Verbose in
  assert_valid_output_schema draft output;
  let errors = require_list_field "errors" output in
  let ref_unit = require_unit ~keyword_location:"/$dynamicRef" errors in
  Alcotest.(check bool)
    "$dynamicRef valid" false
    (require_bool_field "valid" ref_unit);
  let ref_nested = require_list_field "errors" ref_unit in
  let target =
    require_unit_at ~keyword_location:"/$defs/target/type" ~instance_location:""
      ref_nested
  in
  Alcotest.(check string)
    "dynamicRef target absoluteKeywordLocation"
    (absolute_location draft "dynamic-ref-target" "/$defs/target/type")
    (require_string_field "absoluteKeywordLocation" target)

let drafts =
  [
    {
      name = "draft2019-09";
      output_schema_path =
        "test/suite/output-tests/draft2019-09/output-schema.json";
      layer = (module Jsonschema_validation.Draft2019_09);
      supports_prefix_items = false;
      supports_additional_items = true;
      supports_recursive_ref = true;
      supports_dynamic_ref = false;
    };
    {
      name = "draft2020-12";
      output_schema_path =
        "test/suite/output-tests/draft2020-12/output-schema.json";
      layer = (module Jsonschema_validation.Draft2020_12);
      supports_prefix_items = true;
      supports_additional_items = false;
      supports_recursive_ref = false;
      supports_dynamic_ref = true;
    };
  ]

let tests_for_draft draft =
  let common_tests =
    [
      Alcotest.test_case "flag validates against output schema" `Quick
        (test_flag_output_schema draft);
      Alcotest.test_case "basic errors are flat" `Quick
        (test_basic_errors_are_flat draft);
      Alcotest.test_case "detailed errors are hierarchical" `Quick
        (test_detailed_errors_are_hierarchical draft);
      Alcotest.test_case "basic anyOf errors are flat" `Quick
        (test_basic_anyof_errors_are_flat draft);
      Alcotest.test_case "detailed anyOf errors are hierarchical" `Quick
        (test_detailed_anyof_errors_are_hierarchical draft);
      Alcotest.test_case "basic oneOf zero-match errors are flat" `Quick
        (test_basic_oneof_zero_errors_are_flat draft);
      Alcotest.test_case "detailed oneOf zero-match errors are hierarchical"
        `Quick
        (test_detailed_oneof_zero_errors_are_hierarchical draft);
      Alcotest.test_case "basic oneOf multi-match has keyword error" `Quick
        (test_basic_oneof_multi_match_has_keyword_error draft);
      Alcotest.test_case "not error is keyword unit" `Quick
        (test_not_error_is_keyword_unit draft);
      Alcotest.test_case "conditional then error uses selected branch" `Quick
        (test_conditional_then_error_uses_selected_branch draft);
      Alcotest.test_case "conditional else error uses selected branch" `Quick
        (test_conditional_else_error_uses_selected_branch draft);
      Alcotest.test_case "detailed conditional then uses selected branch" `Quick
        (test_detailed_conditional_then_error_uses_selected_branch draft);
      Alcotest.test_case "detailed conditional else uses selected branch" `Quick
        (test_detailed_conditional_else_error_uses_selected_branch draft);
      Alcotest.test_case "ref error has absolute keyword location" `Quick
        (test_ref_error_has_absolute_keyword_location draft);
      Alcotest.test_case
        "resolved ref error has target absolute keyword location" `Quick
        (test_resolved_ref_error_has_target_absolute_keyword_location draft);
      Alcotest.test_case
        "detailed resolved ref error has target absolute keyword location"
        `Quick
        (test_detailed_resolved_ref_error_has_target_absolute_keyword_location
           draft);
      Alcotest.test_case "detailed properties are hierarchical" `Quick
        (test_detailed_properties_are_hierarchical draft);
      Alcotest.test_case "detailed patternProperties are hierarchical" `Quick
        (test_detailed_pattern_properties_are_hierarchical draft);
      Alcotest.test_case "detailed additionalProperties are hierarchical" `Quick
        (test_detailed_additional_properties_are_hierarchical draft);
      Alcotest.test_case "detailed items are hierarchical" `Quick
        (test_detailed_items_are_hierarchical draft);
      Alcotest.test_case "detailed contains is hierarchical" `Quick
        (test_detailed_contains_is_hierarchical draft);
      Alcotest.test_case "detailed unevaluatedItems are hierarchical" `Quick
        (test_detailed_unevaluated_items_are_hierarchical draft);
      Alcotest.test_case "detailed dependentSchemas are hierarchical" `Quick
        (test_detailed_dependent_schemas_are_hierarchical draft);
      Alcotest.test_case "detailed propertyNames are hierarchical" `Quick
        (test_detailed_property_names_are_hierarchical draft);
      Alcotest.test_case "detailed unevaluatedProperties are hierarchical"
        `Quick
        (test_detailed_unevaluated_properties_are_hierarchical draft);
      Alcotest.test_case "verbose valid annotations are hierarchical" `Quick
        (test_verbose_valid_annotations_are_hierarchical draft);
      Alcotest.test_case "verbose includes successful keyword nodes" `Quick
        (test_verbose_includes_successful_keyword_nodes draft);
      Alcotest.test_case "verbose allOf errors are hierarchical" `Quick
        (test_verbose_allof_errors_are_hierarchical draft);
      Alcotest.test_case "verbose anyOf errors are hierarchical" `Quick
        (test_verbose_anyof_errors_are_hierarchical draft);
      Alcotest.test_case "verbose oneOf zero-match errors are hierarchical"
        `Quick
        (test_verbose_oneof_zero_errors_are_hierarchical draft);
      Alcotest.test_case "verbose oneOf multi-match has keyword unit" `Quick
        (test_verbose_oneof_multi_match_has_keyword_unit draft);
      Alcotest.test_case "verbose not error is hierarchical" `Quick
        (test_verbose_not_error_is_hierarchical draft);
      Alcotest.test_case "verbose resolved ref keeps ref node and target error"
        `Quick
        (test_verbose_resolved_ref_keeps_ref_node_and_target_error draft);
      Alcotest.test_case "verbose conditional selected branch is hierarchical"
        `Quick
        (test_verbose_conditional_selected_branch_is_hierarchical draft);
      Alcotest.test_case "verbose items are hierarchical" `Quick
        (test_verbose_items_are_hierarchical draft);
      Alcotest.test_case "verbose patternProperties are hierarchical" `Quick
        (test_verbose_pattern_properties_are_hierarchical draft);
      Alcotest.test_case "verbose contains is hierarchical" `Quick
        (test_verbose_contains_is_hierarchical draft);
      Alcotest.test_case "verbose contains bounds are modifier units" `Quick
        (test_verbose_contains_bounds_are_modifier_units draft);
      Alcotest.test_case "verbose unevaluatedItems are hierarchical" `Quick
        (test_verbose_unevaluated_items_are_hierarchical draft);
      Alcotest.test_case "verbose dependentSchemas are hierarchical" `Quick
        (test_verbose_dependent_schemas_are_hierarchical draft);
      Alcotest.test_case "verbose dependencies are hierarchical" `Quick
        (test_verbose_dependencies_are_hierarchical draft);
      Alcotest.test_case "verbose propertyNames are hierarchical" `Quick
        (test_verbose_property_names_are_hierarchical draft);
      Alcotest.test_case "verbose unevaluatedProperties are hierarchical" `Quick
        (test_verbose_unevaluated_properties_are_hierarchical draft);
      Alcotest.test_case "verbose direct assertion keywords are output units"
        `Quick
        (test_verbose_direct_assertion_keywords_are_output_units draft);
    ]
  in
  let prefix_items_tests =
    if draft.supports_prefix_items then
      [
        Alcotest.test_case "detailed prefixItems are hierarchical" `Quick
          (test_detailed_prefix_items_are_hierarchical draft);
        Alcotest.test_case "verbose prefixItems are hierarchical" `Quick
          (test_verbose_prefix_items_are_hierarchical draft);
      ]
    else []
  in
  let additional_items_tests =
    if draft.supports_additional_items then
      [
        Alcotest.test_case "verbose additionalItems are hierarchical" `Quick
          (test_verbose_additional_items_are_hierarchical draft);
      ]
    else []
  in
  let recursive_ref_tests =
    if draft.supports_recursive_ref then
      [
        Alcotest.test_case "recursiveRef error has absolute keyword location"
          `Quick
          (test_recursive_ref_error_has_absolute_keyword_location draft);
        Alcotest.test_case
          "detailed recursiveRef target error has absolute keyword location"
          `Quick
          (test_detailed_recursive_ref_target_error_has_absolute_keyword_location
             draft);
        Alcotest.test_case
          "verbose recursiveRef keeps ref node and target error" `Quick
          (test_verbose_recursive_ref_keeps_ref_node_and_target_error draft);
      ]
    else []
  in
  let dynamic_ref_tests =
    if draft.supports_dynamic_ref then
      [
        Alcotest.test_case "dynamicRef error has absolute keyword location"
          `Quick
          (test_dynamic_ref_error_has_absolute_keyword_location draft);
        Alcotest.test_case
          "detailed dynamicRef target error has absolute keyword location"
          `Quick
          (test_detailed_dynamic_ref_target_error_has_absolute_keyword_location
             draft);
        Alcotest.test_case "verbose dynamicRef keeps ref node and target error"
          `Quick
          (test_verbose_dynamic_ref_keeps_ref_node_and_target_error draft);
      ]
    else []
  in
  ( draft.name,
    common_tests @ prefix_items_tests @ additional_items_tests
    @ recursive_ref_tests @ dynamic_ref_tests )

let () = Alcotest.run "output-structure-suite" (List.map tests_for_draft drafts)
