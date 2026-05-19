module type Layer = Jsonschema_validation.LAYER

type draft = { name : string; rank : int; layer : (module Layer) }

type assertion = {
  location : Jsonschema_core.Json_pointer.t;
  keyword : string;
  expected : (string * Yojson.Safe.t) list;
}

type annotation_test = { instance : Yojson.Safe.t; assertions : assertion list }

type annotation_case = {
  description : string;
  compatibility : string option;
  schema : Yojson.Safe.t;
  tests : annotation_test list;
}

let drafts =
  [
    {
      name = "draft03";
      rank = 3;
      layer = (module Jsonschema_validation.Draft03);
    };
    {
      name = "draft04";
      rank = 4;
      layer = (module Jsonschema_validation.Draft04);
    };
    {
      name = "draft06";
      rank = 6;
      layer = (module Jsonschema_validation.Draft06);
    };
    {
      name = "draft07";
      rank = 7;
      layer = (module Jsonschema_validation.Draft07);
    };
    {
      name = "draft2019-09";
      rank = 2019;
      layer = (module Jsonschema_validation.Draft2019_09);
    };
    {
      name = "draft2020-12";
      rank = 2020;
      layer = (module Jsonschema_validation.Draft2020_12);
    };
  ]

let fail_json message json =
  Alcotest.failf "%s: %s" message (Yojson.Safe.to_string json)

let field key = function
  | `Assoc pairs -> List.assoc_opt key pairs
  | json -> fail_json "expected object" json

let required_field key json =
  match field key json with
  | Some value -> value
  | None -> fail_json ("missing field " ^ key) json

let string_field key json =
  match required_field key json with
  | `String value -> value
  | value -> fail_json ("field " ^ key ^ " must be string") value

let optional_string_field key json =
  match field key json with
  | None -> None
  | Some (`String value) -> Some value
  | Some value -> fail_json ("field " ^ key ^ " must be string") value

let list_field key json =
  match required_field key json with
  | `List values -> values
  | value -> fail_json ("field " ^ key ^ " must be array") value

let object_field key json =
  match required_field key json with
  | `Assoc pairs -> pairs
  | value -> fail_json ("field " ^ key ^ " must be object") value

let pointer_of_string s =
  match Jsonschema_core.Json_pointer.of_string s with
  | Ok pointer -> pointer
  | Error message -> Alcotest.fail message

let parse_assertion json =
  {
    location = pointer_of_string (string_field "location" json);
    keyword = string_field "keyword" json;
    expected = object_field "expected" json;
  }

let parse_test json =
  {
    instance = required_field "instance" json;
    assertions = List.map parse_assertion (list_field "assertions" json);
  }

let parse_case json =
  {
    description = string_field "description" json;
    compatibility = optional_string_field "compatibility" json;
    schema = required_field "schema" json;
    tests = List.map parse_test (list_field "tests" json);
  }

let parse_suite path =
  let json = Yojson.Safe.from_file path in
  List.map parse_case (list_field "suite" json)

let rank_of_release = function
  | "1" -> 1
  | "2" -> 2
  | "3" -> 3
  | "4" -> 4
  | "6" -> 6
  | "7" -> 7
  | "2019" -> 2019
  | "2020" -> 2020
  | value -> Alcotest.failf "unknown compatibility release: %s" value

let compatible_constraint draft constraint_ =
  let len = String.length constraint_ in
  if len >= 2 && String.sub constraint_ 0 2 = "<=" then
    draft.rank <= rank_of_release (String.sub constraint_ 2 (len - 2))
  else if len >= 1 && constraint_.[0] = '=' then
    draft.rank = rank_of_release (String.sub constraint_ 1 (len - 1))
  else draft.rank >= rank_of_release constraint_

let compatible draft = function
  | None -> true
  | Some compatibility ->
      String.split_on_char ',' compatibility
      |> List.for_all (compatible_constraint draft)

let hex_digit n =
  Char.chr (if n < 10 then Char.code '0' + n else Char.code 'A' + n - 10)

let percent_encode_fragment_pointer pointer =
  let pointer = Jsonschema_core.Json_pointer.to_string pointer in
  let buffer = Buffer.create (String.length pointer) in
  String.iter
    (fun c ->
      let code = Char.code c in
      let unreserved =
        (code >= Char.code 'A' && code <= Char.code 'Z')
        || (code >= Char.code 'a' && code <= Char.code 'z')
        || (code >= Char.code '0' && code <= Char.code '9')
        || c = '-' || c = '.' || c = '_' || c = '~' || c = '/' || c = '!'
        || c = '$' || c = '&' || c = '\'' || c = '(' || c = ')' || c = '*'
        || c = '+' || c = ',' || c = ';' || c = '=' || c = ':' || c = '@'
        || c = '?'
      in
      if unreserved then Buffer.add_char buffer c
      else begin
        Buffer.add_char buffer '%';
        Buffer.add_char buffer (hex_digit (code lsr 4));
        Buffer.add_char buffer (hex_digit (code land 0xF))
      end)
    pointer;
  Buffer.contents buffer

let schema_location_string pointer =
  "#" ^ percent_encode_fragment_pointer pointer

let actual_annotations_for assertion result =
  result.Jsonschema_validation.annotations
  |> List.filter (fun (annotation : Jsonschema_validation.annotation) ->
      annotation.keyword = assertion.keyword
      && annotation.instance_location = assertion.location)
  |> List.map (fun (annotation : Jsonschema_validation.annotation) ->
      (schema_location_string annotation.schema_location, annotation.value))

let json_equal = Jsonschema_core.Instance.json_equal

let check_expected_pairs ~case_description ~draft_name assertion actual =
  let missing =
    List.filter
      (fun (expected_location, expected_value) ->
        match List.assoc_opt expected_location actual with
        | Some actual_value -> not (json_equal expected_value actual_value)
        | None -> true)
      assertion.expected
  in
  let extra =
    List.filter
      (fun (actual_location, _) ->
        not (List.mem_assoc actual_location assertion.expected))
      actual
  in
  if missing <> [] || extra <> [] then
    Alcotest.failf "%s / %s / %s at %s expected %s got %s" draft_name
      case_description assertion.keyword
      (Jsonschema_core.Json_pointer.to_string assertion.location)
      (Yojson.Safe.to_string (`Assoc assertion.expected))
      (Yojson.Safe.to_string (`Assoc actual))

let run_case draft case =
  let module Layer = (val draft.layer : Layer) in
  let evaluator = Layer.compile_result case.schema in
  List.iter
    (fun test ->
      let result = Layer.evaluate evaluator test.instance in
      Alcotest.(check bool)
        "annotation tests require valid evaluation" true result.valid;
      List.iter
        (fun assertion ->
          let actual = actual_annotations_for assertion result in
          check_expected_pairs ~case_description:case.description
            ~draft_name:draft.name assertion actual)
        test.assertions)
    case.tests

let test_cases_for_draft suite_name draft cases =
  cases
  |> List.filter (fun case -> compatible draft case.compatibility)
  |> List.map (fun case ->
      Alcotest.test_case
        (suite_name ^ ": " ^ case.description)
        `Quick
        (fun () -> run_case draft case))

let suite_cases =
  [
    ("meta-data", "test/suite/annotations/tests/meta-data.json");
    ("applicators", "test/suite/annotations/tests/applicators.json");
    ("content", "test/suite/annotations/tests/content.json");
    ("core", "test/suite/annotations/tests/core.json");
    ("format", "test/suite/annotations/tests/format.json");
    ("unevaluated", "test/suite/annotations/tests/unevaluated.json");
    ("unknown", "test/suite/annotations/tests/unknown.json");
  ]

let cases_by_suite =
  List.map
    (fun (suite_name, path) ->
      let path = Test_suite_support.resolve_repo_path path in
      (suite_name, parse_suite path))
    suite_cases

let () =
  let groups =
    List.map
      (fun draft ->
        let cases =
          List.concat_map
            (fun (suite_name, cases) ->
              test_cases_for_draft suite_name draft cases)
            cases_by_suite
        in
        (draft.name, cases))
      drafts
  in
  Alcotest.run "annotations-suite" groups
