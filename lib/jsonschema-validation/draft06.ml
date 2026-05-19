(** Draft-06 vocabulary — keyword compilers. *)

let object_keywords : Jsonschema_core.Compiler.keyword_compiler list =
  [
    Kw_object.compile_properties;
    Kw_object.compile_pattern_properties;
    Kw_object.compile_additional_properties;
    Kw_object.compile_max_properties;
    Kw_object.compile_min_properties;
    Kw_object.compile_required;
    Kw_object.compile_dependencies;
    Kw_object.compile_property_names;
  ]

let all_keywords : Jsonschema_core.Compiler.keyword_compiler list =
  [
    Kw_type.compilers;
    Kw_numeric.compilers;
    Kw_string.compilers;
    Kw_array.compilers;
    object_keywords;
    Kw_logic.compilers;
    Kw_format.draft06_compilers;
  ]
  |> List.flatten
