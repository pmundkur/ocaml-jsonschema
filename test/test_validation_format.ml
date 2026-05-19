open Jsonschema_validation

let is_valid_format_json_with (module Draft : LAYER) format_name instance =
  let schema = `Assoc [ ("format", `String format_name) ] in
  Draft.compile ~format_assertion:true schema |> fun validator ->
  Draft.is_valid validator instance

let is_valid_format_json format_name instance =
  is_valid_format_json_with (module Draft07) format_name instance

let is_valid_format format_name value =
  is_valid_format_json format_name (`String value)

let is_valid_format_with layer format_name value =
  is_valid_format_json_with layer format_name (`String value)

let korean_example_email = "실례@실례.테스트"

let test_hostname_ascii_valid () =
  Alcotest.(check bool)
    "example.com" true
    (is_valid_format "hostname" "example.com")

let test_hostname_punycode_valid () =
  Alcotest.(check bool)
    "punycoded hostname" true
    (is_valid_format "hostname" "xn--9n2bp8q.xn--9t4b11yi5a")

let test_hostname_unicode_rejected () =
  Alcotest.(check bool)
    "unicode hostname rejected" false
    (is_valid_format "hostname" "mañana.com")

let test_hostname_fullwidth_dot_rejected () =
  Alcotest.(check bool)
    "fullwidth dot rejected" false
    (is_valid_format "hostname" "example。com")

let test_idn_hostname_unicode_valid () =
  Alcotest.(check bool)
    "unicode idn hostname" true
    (is_valid_format "idn-hostname" "mañana.com")

let test_idn_hostname_fullwidth_dot_valid () =
  Alcotest.(check bool)
    "fullwidth dot normalized" true
    (is_valid_format "idn-hostname" "mañana。com")

let test_idn_hostname_invalid_context_rejected () =
  Alcotest.(check bool)
    "illegal leading combining mark rejected" false
    (is_valid_format "idn-hostname" "\204\128hello")

let test_email_ascii_valid () =
  Alcotest.(check bool)
    "ascii email" true
    (is_valid_format "email" "joe.bloggs@example.com")

let test_email_quoted_local_valid () =
  Alcotest.(check bool)
    "quoted local part" true
    (is_valid_format "email" "\"joe bloggs\"@example.com")

let test_email_domain_literal_valid () =
  Alcotest.(check bool)
    "ipv4 domain literal" true
    (is_valid_format "email" "joe@[192.168.0.1]")

let test_email_unicode_rejected () =
  Alcotest.(check bool)
    "unicode email rejected" false
    (is_valid_format "email" korean_example_email)

let test_email_consecutive_dot_rejected () =
  Alcotest.(check bool)
    "consecutive local dots rejected" false
    (is_valid_format "email" "te..st@example.com")

let test_idn_email_unicode_valid () =
  Alcotest.(check bool)
    "unicode idn email" true
    (is_valid_format "idn-email" korean_example_email)

let test_idn_email_invalid_domain_rejected () =
  Alcotest.(check bool)
    "invalid idn domain rejected" false
    (is_valid_format "idn-email" "local@\204\128hello")

let test_date_valid_leap_day () =
  Alcotest.(check bool) "leap day" true (is_valid_format "date" "2020-02-29")

let test_date_invalid_leap_day () =
  Alcotest.(check bool)
    "non-leap day" false
    (is_valid_format "date" "2021-02-29")

let test_time_valid_leap_second () =
  Alcotest.(check bool)
    "utc leap second" true
    (is_valid_format "time" "23:59:60Z")

let test_time_invalid_leap_second () =
  Alcotest.(check bool)
    "wrong leap second minute" false
    (is_valid_format "time" "23:58:60Z")

let test_datetime_valid () =
  Alcotest.(check bool)
    "date-time" true
    (is_valid_format "date-time" "1963-06-19T08:30:06.283185Z")

let test_datetime_invalid () =
  Alcotest.(check bool)
    "bad date-time" false
    (is_valid_format "date-time" "1963-06-19T25:30:06Z")

let check_format_cases format_name cases =
  List.iter
    (fun (label, value, expected) ->
      Alcotest.(check bool) label expected (is_valid_format format_name value))
    cases

let test_ipv4_valid () =
  Alcotest.(check bool) "ipv4" true (is_valid_format "ipv4" "192.168.0.1")

let test_ipv4_leading_zero_rejected () =
  Alcotest.(check bool)
    "leading zero" false
    (is_valid_format "ipv4" "192.168.0.01")

let test_ipv6_valid () =
  Alcotest.(check bool) "ipv6" true (is_valid_format "ipv6" "2001:db8::1")

let test_ipv6_zone_id_rejected () =
  Alcotest.(check bool)
    "zone id rejected" false
    (is_valid_format "ipv6" "fe80::1%eth0")

let test_uri_valid () =
  Alcotest.(check bool)
    "uri" true
    (is_valid_format "uri" "http://foo.bar/?baz=qux#quux")

let test_uri_relative_rejected () =
  Alcotest.(check bool)
    "relative uri rejected" false
    (is_valid_format "uri" "abc")

let test_uri_reference_relative_valid () =
  Alcotest.(check bool)
    "relative reference" true
    (is_valid_format "uri-reference" "abc")

let test_uri_reference_bad_percent_rejected () =
  Alcotest.(check bool)
    "bad percent" false
    (is_valid_format "uri-reference" "%zz")

let test_iri_valid_unicode () =
  Alcotest.(check bool)
    "unicode iri" true
    (is_valid_format "iri" "http://example.com/路径")

let test_iri_space_rejected () =
  Alcotest.(check bool)
    "space rejected" false
    (is_valid_format "iri" "http://example.com/a b")

let test_iri_reference_relative_valid () =
  Alcotest.(check bool)
    "unicode iri-reference" true
    (is_valid_format "iri-reference" "/路径")

let test_uri_template_valid () =
  Alcotest.(check bool)
    "uri-template" true
    (is_valid_format "uri-template" "{+path}/here")

let test_uri_template_unbalanced_rejected () =
  Alcotest.(check bool)
    "unbalanced template" false
    (is_valid_format "uri-template" "{path")

let test_uri_template_rfc6570_syntax_cases () =
  check_format_cases "uri-template"
    [
      ("uri-template empty template", "", true);
      ( "uri-template corpus absolute",
        "http://example.com/dictionary/{term:1}/{term}",
        true );
      ("uri-template corpus relative", "dictionary/{term:1}/{term}", true);
      ("uri-template pct-encoded literal", "/a%20b/{var}", true);
      ("uri-template unicode iri literal", "/路径/{var}", true);
      ("uri-template simple expression", "{var}", true);
      ("uri-template reserved operator", "{+path}/here", true);
      ("uri-template fragment operator", "{#fragment}", true);
      ("uri-template label operator", "{.who}", true);
      ("uri-template path operator explode", "{/segments*}", true);
      ("uri-template path parameter operator", "{;x,y}", true);
      ("uri-template query operator", "{?q,lang}", true);
      ("uri-template query continuation operator", "{&x,y}", true);
      ("uri-template future-reserved operator", "{=var}", true);
      ("uri-template dotted variable", "{var.name}", true);
      ("uri-template pct-encoded variable", "{var%20name}", true);
      ("uri-template max prefix", "{var:9999}", true);
      ("uri-template explode modifier", "{var*}", true);
      ("uri-template unmatched close brace", "path}", false);
      ("uri-template nested expression", "{{var}}", false);
      ("uri-template empty expression", "{}", false);
      ("uri-template operator without variables", "{+}", false);
      ("uri-template empty varspec", "{var,,x}", false);
      ("uri-template invalid operator", "{$var}", false);
      ("uri-template excluded expression character", "{var$}", false);
      ("uri-template trailing dot in varname", "{var.}", false);
      ("uri-template doubled dot in varname", "{var..name}", false);
      ("uri-template incomplete pct varname", "{var%}", false);
      ("uri-template bad pct varname", "{var%2G}", false);
      ("uri-template zero prefix", "{var:0}", false);
      ("uri-template empty prefix", "{var:}", false);
      ("uri-template too long prefix", "{var:10000}", false);
      ("uri-template combined prefix explode", "{var:3*}", false);
      ("uri-template colon before explode", "{var:*}", false);
      ("uri-template literal space", "bad space", false);
      ("uri-template bad literal percent", "bad%zz", false);
      ("uri-template incomplete literal percent", "bad%", false);
    ]

let test_json_pointer_valid () =
  Alcotest.(check bool)
    "json pointer" true
    (is_valid_format "json-pointer" "/foo/0")

let test_json_pointer_bad_escape_rejected () =
  Alcotest.(check bool)
    "bad escape" false
    (is_valid_format "json-pointer" "/foo~2bar")

let test_relative_json_pointer_valid () =
  Alcotest.(check bool)
    "relative json pointer" true
    (is_valid_format "relative-json-pointer" "1/then")

let test_relative_json_pointer_index_manipulation () =
  List.iter
    (fun (name, value, expected) ->
      Alcotest.(check bool)
        name expected
        (is_valid_format "relative-json-pointer" value))
    [
      ("relative json pointer hash", "0#", true);
      ("relative json pointer plus index", "0+1/foo", true);
      ("relative json pointer minus index", "2-1/foo", true);
      ("relative json pointer plus zero", "0+0", true);
      ("relative json pointer plus leading zero rejected", "0+01", false);
      ("relative json pointer missing manipulation index rejected", "0+", false);
      ("relative json pointer bad tail escape rejected", "1/foo~2bar", false);
    ]

let test_relative_json_pointer_leading_zero_rejected () =
  Alcotest.(check bool)
    "leading zero" false
    (is_valid_format "relative-json-pointer" "01")

let test_regex_ecmascript_valid () =
  Alcotest.(check bool)
    "ecmascript regex" true
    (is_valid_format "regex" "\\p{Script=Greek}")

let test_regex_invalid_rejected () =
  Alcotest.(check bool) "invalid regex" false (is_valid_format "regex" "^(abc]")

let test_unknown_format_ignored () =
  Alcotest.(check bool)
    "unknown string format ignored" true
    (is_valid_format "unknown" "not checked")

let test_format_ignores_non_strings () =
  Alcotest.(check bool)
    "non-string ignored" true
    (is_valid_format_json "email" (`Int 12))

let test_draft06_hostname_allows_rfc1123_double_hyphen () =
  Alcotest.(check bool)
    "draft06 RFC1123 hostname" true
    (is_valid_format_with (module Draft06) "hostname" "ab--cd.example")

let test_draft07_hostname_rejects_idna_invalid_double_hyphen () =
  Alcotest.(check bool)
    "draft07 IDNA hostname" false
    (is_valid_format_with (module Draft07) "hostname" "ab--cd.example")

let test_draft06_ignores_newer_only_formats () =
  Alcotest.(check bool)
    "draft06 ignores uuid" true
    (is_valid_format_with (module Draft06) "uuid" "not-a-uuid");
  Alcotest.(check bool)
    "draft06 ignores duration" true
    (is_valid_format_with (module Draft06) "duration" "not-a-duration")

let test_draft07_ignores_newer_only_formats () =
  Alcotest.(check bool)
    "draft07 ignores uuid" true
    (is_valid_format_with (module Draft07) "uuid" "not-a-uuid");
  Alcotest.(check bool)
    "draft07 ignores duration" true
    (is_valid_format_with (module Draft07) "duration" "not-a-duration")

let () =
  Alcotest.run "validation-format"
    [
      ( "hostname",
        [
          Alcotest.test_case "ascii valid" `Quick test_hostname_ascii_valid;
          Alcotest.test_case "punycode valid" `Quick
            test_hostname_punycode_valid;
          Alcotest.test_case "unicode rejected" `Quick
            test_hostname_unicode_rejected;
          Alcotest.test_case "fullwidth dot rejected" `Quick
            test_hostname_fullwidth_dot_rejected;
        ] );
      ( "idn-hostname",
        [
          Alcotest.test_case "unicode valid" `Quick
            test_idn_hostname_unicode_valid;
          Alcotest.test_case "fullwidth dot valid" `Quick
            test_idn_hostname_fullwidth_dot_valid;
          Alcotest.test_case "invalid context rejected" `Quick
            test_idn_hostname_invalid_context_rejected;
        ] );
      ( "email",
        [
          Alcotest.test_case "ascii valid" `Quick test_email_ascii_valid;
          Alcotest.test_case "quoted local valid" `Quick
            test_email_quoted_local_valid;
          Alcotest.test_case "domain literal valid" `Quick
            test_email_domain_literal_valid;
          Alcotest.test_case "unicode rejected" `Quick
            test_email_unicode_rejected;
          Alcotest.test_case "consecutive dot rejected" `Quick
            test_email_consecutive_dot_rejected;
        ] );
      ( "idn-email",
        [
          Alcotest.test_case "unicode valid" `Quick test_idn_email_unicode_valid;
          Alcotest.test_case "invalid domain rejected" `Quick
            test_idn_email_invalid_domain_rejected;
        ] );
      ( "date-time",
        [
          Alcotest.test_case "date valid leap day" `Quick
            test_date_valid_leap_day;
          Alcotest.test_case "date invalid leap day" `Quick
            test_date_invalid_leap_day;
          Alcotest.test_case "time valid leap second" `Quick
            test_time_valid_leap_second;
          Alcotest.test_case "time invalid leap second" `Quick
            test_time_invalid_leap_second;
          Alcotest.test_case "datetime valid" `Quick test_datetime_valid;
          Alcotest.test_case "datetime invalid" `Quick test_datetime_invalid;
        ] );
      ( "ip",
        [
          Alcotest.test_case "ipv4 valid" `Quick test_ipv4_valid;
          Alcotest.test_case "ipv4 leading zero rejected" `Quick
            test_ipv4_leading_zero_rejected;
          Alcotest.test_case "ipv6 valid" `Quick test_ipv6_valid;
          Alcotest.test_case "ipv6 zone id rejected" `Quick
            test_ipv6_zone_id_rejected;
        ] );
      ( "uri",
        [
          Alcotest.test_case "uri valid" `Quick test_uri_valid;
          Alcotest.test_case "uri relative rejected" `Quick
            test_uri_relative_rejected;
          Alcotest.test_case "uri-reference relative valid" `Quick
            test_uri_reference_relative_valid;
          Alcotest.test_case "uri-reference bad percent rejected" `Quick
            test_uri_reference_bad_percent_rejected;
          Alcotest.test_case "iri valid unicode" `Quick test_iri_valid_unicode;
          Alcotest.test_case "iri space rejected" `Quick test_iri_space_rejected;
          Alcotest.test_case "iri-reference relative valid" `Quick
            test_iri_reference_relative_valid;
          Alcotest.test_case "uri-template valid" `Quick test_uri_template_valid;
          Alcotest.test_case "uri-template unbalanced rejected" `Quick
            test_uri_template_unbalanced_rejected;
          Alcotest.test_case "uri-template RFC6570 syntax cases" `Quick
            test_uri_template_rfc6570_syntax_cases;
        ] );
      ( "pointer",
        [
          Alcotest.test_case "json pointer valid" `Quick test_json_pointer_valid;
          Alcotest.test_case "json pointer bad escape rejected" `Quick
            test_json_pointer_bad_escape_rejected;
          Alcotest.test_case "relative json pointer valid" `Quick
            test_relative_json_pointer_valid;
          Alcotest.test_case "relative json pointer index manipulation" `Quick
            test_relative_json_pointer_index_manipulation;
          Alcotest.test_case "relative json pointer leading zero rejected"
            `Quick test_relative_json_pointer_leading_zero_rejected;
        ] );
      ( "regex",
        [
          Alcotest.test_case "ecmascript valid" `Quick
            test_regex_ecmascript_valid;
          Alcotest.test_case "invalid rejected" `Quick
            test_regex_invalid_rejected;
        ] );
      ( "draft-aware format tables",
        [
          Alcotest.test_case "draft06 hostname RFC1123" `Quick
            test_draft06_hostname_allows_rfc1123_double_hyphen;
          Alcotest.test_case "draft07 hostname IDNA" `Quick
            test_draft07_hostname_rejects_idna_invalid_double_hyphen;
          Alcotest.test_case "draft06 ignores newer-only formats" `Quick
            test_draft06_ignores_newer_only_formats;
          Alcotest.test_case "draft07 ignores newer-only formats" `Quick
            test_draft07_ignores_newer_only_formats;
        ] );
      ( "keyword policy",
        [
          Alcotest.test_case "unknown format ignored" `Quick
            test_unknown_format_ignored;
          Alcotest.test_case "non-string ignored" `Quick
            test_format_ignores_non_strings;
        ] );
    ]
