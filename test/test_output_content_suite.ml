module type Layer = Jsonschema_validation.LAYER

type draft = {
  name : string;
  root : string;
  output_schema_uri : string;
  output_schema_path : string;
  layer : (module Layer);
}

type output_test = {
  description : string;
  data : Yojson.Safe.t;
  expected_basic : Yojson.Safe.t;
}

type output_case = {
  description : string;
  schema : Yojson.Safe.t;
  tests : output_test list;
}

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

let list_json = function
  | `List values -> values
  | value -> fail_json "expected array" value

let parse_output_test json =
  let output = required_field "output" json in
  let expected_basic = required_field "basic" output in
  {
    description = string_field "description" json;
    data = required_field "data" json;
    expected_basic;
  }

let parse_output_case json =
  {
    description = string_field "description" json;
    schema = required_field "schema" json;
    tests =
      required_field "tests" json |> list_json |> List.map parse_output_test;
  }

let parse_cases path =
  Yojson.Safe.from_file path |> list_json |> List.map parse_output_case

let strip_trailing_hash s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '#' then String.sub s 0 (len - 1) else s

let retriever output_schema_uri output_schema =
 fun uri ->
  let key = strip_trailing_hash (Uri.to_string uri) in
  if key = output_schema_uri then Some output_schema else None

let run_output_test draft (case : output_case) (test : output_test) =
  let module Layer = (val draft.layer : Layer) in
  let output_schema =
    Yojson.Safe.from_file
      (Test_suite_support.resolve_repo_path draft.output_schema_path)
  in
  let retriever = retriever draft.output_schema_uri output_schema in
  let output_validator =
    Layer.compile ~format_assertion:true ~retriever test.expected_basic
  in
  let evaluator = Layer.compile_result case.schema in
  let result = Layer.evaluate evaluator test.data in
  let output = result.output Jsonschema_validation.Basic in
  match Layer.validate output_validator output with
  | [] -> ()
  | errors ->
      Alcotest.failf "%s / %s / %s output mismatch:\noutput: %s\nerrors:\n%s"
        draft.name case.description test.description
        (Yojson.Safe.pretty_to_string output)
        (String.concat "\n" (List.map Jsonschema_core.Error.to_string errors))

let test_cases_for_file draft file =
  let path = Test_suite_support.resolve_repo_path file in
  parse_cases path
  |> List.concat_map (fun case ->
      List.map
        (fun (test : output_test) ->
          Alcotest.test_case
            (Filename.basename file ^ ": " ^ case.description ^ " / "
           ^ test.description)
            `Quick
            (fun () -> run_output_test draft case test))
        case.tests)

let drafts =
  [
    {
      name = "draft2019-09";
      root = "test/suite/output-tests/draft2019-09/content";
      output_schema_uri = "https://json-schema.org/draft/2019-09/output/schema";
      output_schema_path =
        "test/suite/output-tests/draft2019-09/output-schema.json";
      layer = (module Jsonschema_validation.Draft2019_09);
    };
    {
      name = "draft2020-12";
      root = "test/suite/output-tests/draft2020-12/content";
      output_schema_uri = "https://json-schema.org/draft/2020-12/output/schema";
      output_schema_path =
        "test/suite/output-tests/draft2020-12/output-schema.json";
      layer = (module Jsonschema_validation.Draft2020_12);
    };
  ]

let files_for_draft draft =
  [
    Filename.concat draft.root "escape.json";
    Filename.concat draft.root "general.json";
    Filename.concat draft.root "readOnly.json";
    Filename.concat draft.root "type.json";
  ]

let () =
  let groups =
    List.map
      (fun draft ->
        let cases =
          draft |> files_for_draft
          |> List.concat_map (test_cases_for_file draft)
        in
        (draft.name, cases))
      drafts
  in
  Alcotest.run "output-content-suite" groups
