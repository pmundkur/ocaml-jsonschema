open Jsonschema_validation

let intlit s = `Intlit s

let schema keyword value =
  `Assoc
    [
      ("$schema", `String "https://json-schema.org/draft/2020-12/schema");
      (keyword, value);
    ]

let is_valid_2020 schema instance =
  let validator = Draft2020_12.compile ~format_assertion:true schema in
  Draft2020_12.is_valid validator instance

let is_valid_draft04 schema instance =
  let validator = Draft04.compile ~format_assertion:true schema in
  Draft04.is_valid validator instance

let is_valid_draft03 schema instance =
  let validator = Draft03.compile ~format_assertion:true schema in
  Draft03.is_valid validator instance

let two_to_53 = "9007199254740992"
let two_to_53_plus_1 = "9007199254740993"

let test_multiple_of_exact_integer_literal () =
  Alcotest.(check bool)
    "2^53 + 1 is not a multiple of 2" false
    (is_valid_2020 (schema "multipleOf" (`Int 2)) (intlit two_to_53_plus_1))

let test_maximum_exact_integer_literal () =
  Alcotest.(check bool)
    "2^53 + 1 is above maximum 2^53" false
    (is_valid_2020
       (schema "maximum" (intlit two_to_53))
       (intlit two_to_53_plus_1))

let test_minimum_exact_integer_literal () =
  Alcotest.(check bool)
    "2^53 is below minimum 2^53 + 1" false
    (is_valid_2020
       (schema "minimum" (intlit two_to_53_plus_1))
       (intlit two_to_53))

let test_exclusive_maximum_exact_integer_literal () =
  Alcotest.(check bool)
    "2^53 is strictly below exclusiveMaximum 2^53 + 1" true
    (is_valid_2020
       (schema "exclusiveMaximum" (intlit two_to_53_plus_1))
       (intlit two_to_53))

let test_exclusive_minimum_exact_integer_literal () =
  Alcotest.(check bool)
    "2^53 + 1 is strictly above exclusiveMinimum 2^53" true
    (is_valid_2020
       (schema "exclusiveMinimum" (intlit two_to_53))
       (intlit two_to_53_plus_1))

let test_draft04_boolean_exclusive_bounds_exact_integer_literals () =
  let maximum_schema =
    `Assoc
      [ ("maximum", intlit two_to_53_plus_1); ("exclusiveMaximum", `Bool true) ]
  in
  let minimum_schema =
    `Assoc [ ("minimum", intlit two_to_53); ("exclusiveMinimum", `Bool true) ]
  in
  Alcotest.(check bool)
    "Draft04 2^53 is below exclusive maximum 2^53 + 1" true
    (is_valid_draft04 maximum_schema (intlit two_to_53));
  Alcotest.(check bool)
    "Draft04 2^53 + 1 is above exclusive minimum 2^53" true
    (is_valid_draft04 minimum_schema (intlit two_to_53_plus_1))

let test_draft03_divisible_by_exact_integer_literal () =
  Alcotest.(check bool)
    "Draft03 2^53 + 1 is not divisible by 2" false
    (is_valid_draft03
       (`Assoc [ ("divisibleBy", `Int 2) ])
       (intlit two_to_53_plus_1))

let () =
  Alcotest.run "numeric-exactness"
    [
      ( "draft2020-12",
        [
          Alcotest.test_case "multipleOf exact integer literal" `Quick
            test_multiple_of_exact_integer_literal;
          Alcotest.test_case "maximum exact integer literal" `Quick
            test_maximum_exact_integer_literal;
          Alcotest.test_case "minimum exact integer literal" `Quick
            test_minimum_exact_integer_literal;
          Alcotest.test_case "exclusiveMaximum exact integer literal" `Quick
            test_exclusive_maximum_exact_integer_literal;
          Alcotest.test_case "exclusiveMinimum exact integer literal" `Quick
            test_exclusive_minimum_exact_integer_literal;
        ] );
      ( "legacy drafts",
        [
          Alcotest.test_case "Draft04 boolean exclusive exact integer literals"
            `Quick test_draft04_boolean_exclusive_bounds_exact_integer_literals;
          Alcotest.test_case "Draft03 divisibleBy exact integer literal" `Quick
            test_draft03_divisible_by_exact_integer_literal;
        ] );
    ]
