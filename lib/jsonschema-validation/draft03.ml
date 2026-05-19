(** Draft-03 vocabulary — keyword compilers. *)

let all_keywords : Jsonschema_core.Compiler.keyword_compiler list =
  [
    Kw_type.draft03_compilers;
    Kw_numeric.draft03_compilers;
    Kw_string.compilers;
    Kw_array.draft04_compilers;
    Kw_object.draft03_compilers;
    Kw_logic.draft03_compilers;
    Kw_format.draft03_compilers;
  ]
  |> List.flatten
