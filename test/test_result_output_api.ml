module type Layer = Jsonschema_validation.LAYER

let check_string_option name expected actual =
  match (expected, actual) with
  | None, None -> ()
  | Some expected, Some actual -> Alcotest.(check string) name expected actual
  | Some expected, None ->
      Alcotest.failf "%s: expected %S, got None" name expected
  | None, Some actual -> Alcotest.failf "%s: expected None, got %S" name actual

let check_public_result_api name (module Layer : Layer) =
  Alcotest.test_case name `Quick (fun () ->
      let schema = `Assoc [ ("title", `String "Root title") ] in
      let evaluator = Layer.compile_result schema in
      let result = Layer.evaluate evaluator (`Int 42) in
      Alcotest.(check bool) "valid" true result.valid;
      Alcotest.(check int) "errors" 0 (List.length result.errors);
      match result.annotations with
      | [ annotation ] ->
          Alcotest.(check string) "keyword" "title" annotation.keyword;
          Alcotest.(check string)
            "value" "Root title"
            (match annotation.value with `String s -> s | _ -> "<not-string>");
          Alcotest.(check string)
            "instance location" ""
            (Jsonschema_core.Json_pointer.to_string annotation.instance_location);
          Alcotest.(check string)
            "schema location" ""
            (Jsonschema_core.Json_pointer.to_string annotation.schema_location);
          Alcotest.(check string)
            "keyword location" "/title"
            (Jsonschema_core.Json_pointer.to_string annotation.keyword_location);
          check_string_option "absolute keyword location" None
            (Option.map Uri.to_string annotation.absolute_keyword_location)
      | annotations ->
          Alcotest.failf "expected one annotation, got %d"
            (List.length annotations))

let assoc_field key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let require_field key json =
  match assoc_field key json with
  | Some value -> value
  | None -> Alcotest.failf "missing field %s" key

let require_string_field key json =
  match require_field key json with
  | `String value -> value
  | value ->
      Alcotest.failf "field %s is not a string: %s" key
        (Yojson.Safe.to_string value)

let require_bool_field key json =
  match require_field key json with
  | `Bool value -> value
  | value ->
      Alcotest.failf "field %s is not a bool: %s" key
        (Yojson.Safe.to_string value)

let require_list_field key json =
  match require_field key json with
  | `List values -> values
  | value ->
      Alcotest.failf "field %s is not a list: %s" key
        (Yojson.Safe.to_string value)

let test_basic_output_metadata_annotation () =
  let schema =
    `Assoc
      [
        ("$schema", `String "https://json-schema.org/draft/2020-12/schema");
        ( "$id",
          `String
            "https://json-schema.org/tests/content/draft2020-12/readOnly/0" );
        ("readOnly", `Bool true);
      ]
  in
  let evaluator = Jsonschema_validation.Draft2020_12.compile_result schema in
  let result = Jsonschema_validation.Draft2020_12.evaluate evaluator (`Int 1) in
  Alcotest.(check bool) "valid" true result.valid;
  let output = result.output Jsonschema_validation.Basic in
  Alcotest.(check bool) "output valid" true (require_bool_field "valid" output);
  match require_list_field "annotations" output with
  | [ annotation ] ->
      Alcotest.(check bool)
        "annotation valid" true
        (require_bool_field "valid" annotation);
      Alcotest.(check string)
        "keywordLocation" "/readOnly"
        (require_string_field "keywordLocation" annotation);
      Alcotest.(check string)
        "absoluteKeywordLocation"
        "https://json-schema.org/tests/content/draft2020-12/readOnly/0#/readOnly"
        (require_string_field "absoluteKeywordLocation" annotation);
      Alcotest.(check string)
        "instanceLocation" ""
        (require_string_field "instanceLocation" annotation);
      Alcotest.(check bool)
        "annotation" true
        (require_bool_field "annotation" annotation)
  | annotations ->
      Alcotest.failf "expected one output annotation, got %d"
        (List.length annotations)

let test_failed_validation_drops_annotations () =
  let schema =
    `Assoc [ ("type", `String "string"); ("readOnly", `Bool true) ]
  in
  let evaluator = Jsonschema_validation.Draft2020_12.compile_result schema in
  let result = Jsonschema_validation.Draft2020_12.evaluate evaluator (`Int 1) in
  Alcotest.(check bool) "valid" false result.valid;
  Alcotest.(check int) "annotations" 0 (List.length result.annotations);
  let output = result.output Jsonschema_validation.Basic in
  Alcotest.(check bool) "output valid" false (require_bool_field "valid" output);
  Alcotest.(check int)
    "errors" 1
    (List.length (require_list_field "errors" output));
  match assoc_field "annotations" output with
  | None -> ()
  | Some value ->
      Alcotest.failf "failed output must not expose annotations: %s"
        (Yojson.Safe.to_string value)

let () =
  Alcotest.run "result-output-api"
    [
      ( "public result api",
        [
          check_public_result_api "draft03"
            (module Jsonschema_validation.Draft03);
          check_public_result_api "draft04"
            (module Jsonschema_validation.Draft04);
          check_public_result_api "draft06"
            (module Jsonschema_validation.Draft06);
          check_public_result_api "draft07"
            (module Jsonschema_validation.Draft07);
          check_public_result_api "draft2019-09"
            (module Jsonschema_validation.Draft2019_09);
          check_public_result_api "draft2020-12"
            (module Jsonschema_validation.Draft2020_12);
        ] );
      ( "basic output",
        [
          Alcotest.test_case "metadata annotation" `Quick
            test_basic_output_metadata_annotation;
          Alcotest.test_case "failed validation drops annotations" `Quick
            test_failed_validation_drops_annotations;
        ] );
    ]
