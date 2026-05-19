(** Draft-04 vocabulary — keyword compilers. *)

let all_keywords : Jsonschema_core.Compiler.keyword_compiler list =
  [
    Kw_type.draft04_compilers;
    Kw_numeric.draft04_compilers;
    Kw_string.compilers;
    Kw_array.draft04_compilers;
    Kw_object.draft04_compilers;
    Kw_logic.compilers;
    Kw_format.draft04_compilers;
  ]
  |> List.flatten
