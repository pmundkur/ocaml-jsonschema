(** Draft 2020-12 vocabulary — keyword compilers. *)

let all_keywords : Jsonschema_core.Compiler.keyword_compiler list =
  [
    Kw_type.compilers;
    Kw_numeric.compilers;
    Kw_string.compilers;
    Kw_array.draft2020_12_compilers;
    Kw_object.draft2020_12_compilers;
    Kw_logic.compilers;
    Kw_conditional.compilers;
    Kw_format.draft2020_12_compilers;
  ]
  |> List.flatten

let applicator_keywords : Jsonschema_core.Compiler.keyword_compiler list =
  [
    [
      Kw_array.compile_prefix_items;
      Kw_array.compile_items_draft2020_12;
      Kw_array.compile_contains_bounded;
      Kw_array.compile_unevaluated_items_simple;
    ];
    [
      Kw_object.compile_properties;
      Kw_object.compile_pattern_properties;
      Kw_object.compile_additional_properties;
      Kw_object.compile_property_names;
      Kw_object.compile_dependent_schemas;
      Kw_object.compile_unevaluated_properties_simple;
    ];
    Kw_logic.compilers;
    Kw_conditional.compilers;
  ]
  |> List.flatten

let format_keywords = Kw_format.draft2020_12_compilers

let validation_vocabulary_uri =
  "https://json-schema.org/draft/2020-12/vocab/validation"

let schema_declares_no_validation_vocabulary ?retriever schema_json =
  match (schema_json, retriever) with
  | `Assoc pairs, Some retrieve -> (
      match List.assoc_opt "$schema" pairs with
      | Some (`String schema_uri) -> (
          match retrieve (Uri.of_string schema_uri) with
          | Some (`Assoc meta_pairs) -> (
              match List.assoc_opt "$vocabulary" meta_pairs with
              | Some (`Assoc vocab) -> (
                  match List.assoc_opt validation_vocabulary_uri vocab with
                  | Some (`Bool true) -> false
                  | _ -> true)
              | _ -> false)
          | _ -> false)
      | _ -> false)
  | _ -> false

let keywords_for_schema ?(format_assertion = false) ?retriever schema_json =
  if schema_declares_no_validation_vocabulary ?retriever schema_json then
    if format_assertion then applicator_keywords @ format_keywords
    else applicator_keywords
  else all_keywords
