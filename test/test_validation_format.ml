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

let check_format_cases format_name cases =
  List.iter
    (fun (label, value, expected) ->
      Alcotest.(check bool) label expected (is_valid_format format_name value))
    cases

let check_format_cases_with layer format_name cases =
  List.iter
    (fun (label, value, expected) ->
      Alcotest.(check bool)
        label expected
        (is_valid_format_with layer format_name value))
    cases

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

let test_email_corpus_edge_cases () =
  check_format_cases "email"
    [
      ("quoted @ in local part valid", "\"joe@bloggs\"@example.com", true);
      ( "quoted double dot in local part valid",
        "\"joe..bloggs\"@example.com",
        true );
      ("ipv6 domain literal valid", "joe.bloggs@[IPv6:::1]", true);
      ("invalid ipv4 domain literal rejected", "joe.bloggs@[127.0.0.300]", false);
      ( "multiple unquoted @ rejected",
        "user1@oceania.org, user2@oceania.org",
        false );
      ( "from header rejected",
        "\"Winston Smith\" <winston.smith@recdep.minitrue> (Records Department)",
        false );
      ("local part required", "@example.com", false);
      ("domain required", "joe.bloggs@", false);
    ]

let test_email_quoted_local_escape_policy () =
  check_format_cases "email"
    [
      ( "escaped quote in quoted local valid",
        "\"joe\\\"bloggs\"@example.com",
        true );
      ( "escaped backslash in quoted local valid",
        "\"joe\\\\bloggs\"@example.com",
        true );
      ("unescaped quote in local rejected", "joe\"bloggs@example.com", false);
      ( "escaped NUL in quoted local rejected",
        "\"joe\\\000bloggs\"@example.com",
        false );
    ]

let test_idn_email_unicode_valid () =
  Alcotest.(check bool)
    "unicode idn email" true
    (is_valid_format "idn-email" korean_example_email)

let test_idn_email_invalid_domain_rejected () =
  Alcotest.(check bool)
    "invalid idn domain rejected" false
    (is_valid_format "idn-email" "local@\204\128hello")

let test_idn_email_edge_cases () =
  check_format_cases "idn-email"
    [
      ("ascii email valid", "joe.bloggs@example.com", true);
      ("unicode local with ascii domain valid", "실례@example.com", true);
      ("ascii local with unicode domain valid", "local@실례.테스트", true);
      ("invalid ascii domain rejected", "local@invalid=domain.com", false);
      ("quoted unicode local valid", "\"실 례\"@example.com", true);
      ("escaped NUL in quoted local rejected", "\"실\\\000례\"@example.com", false);
    ]

let test_date_valid_leap_day () =
  Alcotest.(check bool) "leap day" true (is_valid_format "date" "2020-02-29")

let test_date_invalid_leap_day () =
  Alcotest.(check bool)
    "non-leap day" false
    (is_valid_format "date" "2021-02-29")

let test_date_rejects_non_rfc3339_date_lexemes () =
  check_format_cases "date"
    [
      ("underscore in year rejected", "20_0-01-01", false);
      ("underscore in month rejected", "2020-1_-01", false);
      ("underscore in day rejected", "2020-01-1_", false);
      ("signed positive year rejected", "+020-01-01", false);
      ("signed negative year rejected", "-020-01-01", false);
      ("expanded year rejected", "02020-01-01", false);
    ]

let test_time_valid_leap_second () =
  Alcotest.(check bool)
    "utc leap second" true
    (is_valid_format "time" "23:59:60Z")

let test_time_invalid_leap_second () =
  Alcotest.(check bool)
    "wrong leap second minute" false
    (is_valid_format "time" "23:58:60Z")

let test_time_rejects_non_rfc3339_seconds_lexemes () =
  check_format_cases "time"
    [
      ("single digit second rejected", "01:23:4Z", false);
      ("fraction without integer second rejected", "01:23:.5Z", false);
      ("fraction without fractional digit rejected", "01:23:04.Z", false);
    ]

let test_draft03_time_legacy_policy () =
  check_format_cases_with
    (module Draft03)
    "time"
    [
      ("legacy time without timezone valid", "08:30:06", true);
      ("legacy fractional time valid", "08:30:06.283185", true);
      ("date-time string rejected as time", "2020-11-28T23:55:45Z", false);
      ("timezone suffix rejected", "08:30:06Z", false);
      ("signed hour rejected", "+8:30:06", false);
      ("signed minute rejected", "08:+0:06", false);
      ("signed second rejected", "08:30:+6", false);
      ("single digit fractional second rejected", "08:30:6.0", false);
      ("second exponent rejected", "08:30:06e0", false);
      ("underscore second rejected", "08:30:0_6", false);
      ("fraction without digit rejected", "08:30:06.", false);
    ]

let test_datetime_valid () =
  Alcotest.(check bool)
    "date-time" true
    (is_valid_format "date-time" "1963-06-19T08:30:06.283185Z")

let test_datetime_invalid () =
  Alcotest.(check bool)
    "bad date-time" false
    (is_valid_format "date-time" "1963-06-19T25:30:06Z")

let test_datetime_rejects_non_rfc3339_date_lexemes () =
  check_format_cases "date-time"
    [
      ("underscore in year rejected", "20_0-01-01T00:00:00Z", false);
      ("underscore in month rejected", "2020-1_-01T00:00:00Z", false);
      ("underscore in day rejected", "2020-01-1_T00:00:00Z", false);
      ("signed positive year rejected", "+020-01-01T00:00:00Z", false);
      ("signed negative year rejected", "-020-01-01T00:00:00Z", false);
      ("expanded year rejected", "02020-01-01T00:00:00Z", false);
    ]

let test_datetime_rejects_non_rfc3339_seconds_lexemes () =
  check_format_cases "date-time"
    [
      ("single digit second rejected", "2020-01-01T01:23:4Z", false);
      ("fraction without integer second rejected", "2020-01-01T01:23:.5Z", false);
      ( "fraction without fractional digit rejected",
        "2020-01-01T01:23:04.Z",
        false );
    ]

let test_datetime_leap_second_date_policy () =
  check_format_cases "date-time"
    [
      ("known UTC leap second date valid", "1998-12-31T23:59:60Z", true);
      ( "known leap second with negative offset valid",
        "1998-12-31T15:59:60-08:00",
        true );
      ( "known leap second with positive offset date shift valid",
        "1997-07-01T23:29:60+23:30",
        true );
      ("leap second wrong UTC day rejected", "1998-12-30T23:59:60Z", false);
      ("leap second non-leap month end rejected", "1998-11-30T23:59:60Z", false);
      ( "leap second positive offset wrong UTC day rejected",
        "1998-12-31T23:29:60+23:30",
        false );
    ]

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

let test_uri_authority_ip_literal_cases () =
  check_format_cases "uri"
    [
      ("valid IPv6 literal", "http://[2001:db8::7]/", true);
      ("valid IPvFuture literal", "http://[v7.a]/", true);
      ("non-IP bracketed host rejected", "http://[not-ip]/", false);
      ("bad IPv6 literal rejected", "http://[2001:db8::zz]/", false);
      ("bad bracketed port rejected", "http://[2001:db8::7]:abc/", false);
      ("unbracketed IPv6 rejected", "http://2001:db8::7/", false);
    ]

let test_uri_raw_bracket_cases () =
  check_format_cases "uri"
    [
      ("pct-encoded bracket in path valid", "http://example.com/%5Bx%5D", true);
      ("raw bracket in path rejected", "http://example.com/[x]", false);
      ("raw bracket in query rejected", "http://example.com/?q=[x]", false);
      ("raw bracket in fragment rejected", "http://example.com/#frag[x]", false);
      ("raw bracket in userinfo rejected", "http://[x]@example.com/", false);
      ("fake authority in opaque path rejected", "urn:a://[2001:db8::7]", false);
    ]

let test_uri_reference_relative_valid () =
  check_format_cases "uri-reference"
    [ ("relative reference", "abc", true); ("empty reference", "", true) ]

let test_uri_reference_bad_percent_rejected () =
  Alcotest.(check bool)
    "bad percent" false
    (is_valid_format "uri-reference" "%zz")

let test_uri_reference_authority_ip_literal_cases () =
  check_format_cases "uri-reference"
    [
      ("valid authority IPv6 literal", "//[2001:db8::7]/", true);
      ("valid authority IPvFuture literal", "//[v7.a]/", true);
      ("non-IP bracketed host rejected", "//[not-ip]/", false);
      ("bad IPv6 literal rejected", "//[2001:db8::zz]/", false);
      ("bad bracketed port rejected", "//[2001:db8::7]:abc/", false);
      ("unbracketed IPv6 rejected", "//2001:db8::7/", false);
    ]

let test_uri_reference_path_and_bracket_cases () =
  check_format_cases "uri-reference"
    [
      ("URI with scheme valid", "a:b", true);
      ("relative path first segment colon rejected", "1:a", false);
      ("absolute path colon valid", "/1:a", true);
      ("query colon valid", "?q=1:a", true);
      ("pct-encoded bracket reference valid", "/%5Bx%5D", true);
      ("raw bracket in relative path rejected", "/[x]", false);
      ("fake authority in relative path rejected", "a/b://[2001:db8::7]", false);
      ( "raw bracket in protocol-relative userinfo rejected",
        "//[x]@example.com/",
        false );
    ]

let test_iri_valid_unicode () =
  Alcotest.(check bool)
    "unicode iri" true
    (is_valid_format "iri" "http://example.com/路径")

let test_iri_space_rejected () =
  Alcotest.(check bool)
    "space rejected" false
    (is_valid_format "iri" "http://example.com/a b")

let test_iri_authority_ip_literal_cases () =
  check_format_cases "iri"
    [
      ("valid IPv6 literal", "http://[2001:db8::7]/路径", true);
      ("valid IPvFuture literal", "http://[v7.a]/路径", true);
      ("non-IP bracketed host rejected", "http://[not-ip]/路径", false);
      ("bad IPv6 literal rejected", "http://[2001:db8::zz]/路径", false);
      ("bad bracketed port rejected", "http://[2001:db8::7]:abc/路径", false);
      ("unbracketed IPv6 rejected", "http://2001:db8::7/路径", false);
    ]

let test_iri_invalid_ascii_delimiters () =
  check_format_cases "iri"
    [
      ("unicode iri path still valid", "http://example.com/路径", true);
      ("raw less-than rejected", "http://example.com/<x>", false);
      ("raw greater-than rejected", "http://example.com/>x", false);
      ("raw quote rejected", "http://example.com/\"x", false);
      ("raw brace rejected", "http://example.com/{x}", false);
      ("raw pipe rejected", "http://example.com/|x", false);
      ("raw caret rejected", "http://example.com/^x", false);
      ("raw backtick rejected", "http://example.com/`x", false);
      ("raw bracket in path rejected", "http://example.com/[x]", false);
      ("fake authority in opaque path rejected", "urn:a://[2001:db8::7]", false);
    ]

let test_iri_reference_relative_valid () =
  check_format_cases "iri-reference"
    [
      ("unicode iri-reference", "/路径", true); ("empty iri-reference", "", true);
    ]

let test_iri_reference_authority_ip_literal_cases () =
  check_format_cases "iri-reference"
    [
      ("valid authority IPv6 literal", "//[2001:db8::7]/路径", true);
      ("valid authority IPvFuture literal", "//[v7.a]/路径", true);
      ("non-IP bracketed host rejected", "//[not-ip]/路径", false);
      ("bad IPv6 literal rejected", "//[2001:db8::zz]/路径", false);
      ("bad bracketed port rejected", "//[2001:db8::7]:abc/路径", false);
      ("unbracketed IPv6 rejected", "//2001:db8::7/路径", false);
    ]

let test_iri_reference_path_and_delimiter_cases () =
  check_format_cases "iri-reference"
    [
      ("unicode relative reference valid", "/路径", true);
      ("IRI with scheme valid", "a:b", true);
      ("relative path first segment colon rejected", "1:a", false);
      ("query colon valid", "?q=1:a", true);
      ("raw less-than rejected", "/<x>", false);
      ("raw brace rejected", "/{x}", false);
      ("raw bracket in relative path rejected", "/[x]", false);
      ("fake authority in relative path rejected", "a/b://[2001:db8::7]", false);
      ( "raw bracket in protocol-relative userinfo rejected",
        "//[x]@example.com/",
        false );
    ]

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

let uuid_corpus_policy_cases =
  [
    ("all upper-case", "2EB8AA08-AA98-11EA-B4AA-73B441D16380", true);
    ("all lower-case", "2eb8aa08-aa98-11ea-b4aa-73b441d16380", true);
    ("mixed case", "2eb8aa08-AA98-11ea-B4Aa-73B441D16380", true);
    ("all zeroes is valid", "00000000-0000-0000-0000-000000000000", true);
    ("wrong length", "2eb8aa08-aa98-11ea-b4aa-73b441d1638", false);
    ("missing section", "2eb8aa08-aa98-11ea-73b441d16380", false);
    ("bad characters not hex", "2eb8aa08-aa98-11ea-b4ga-73b441d16380", false);
    ("no dashes", "2eb8aa08aa9811eab4aa73b441d16380", false);
    ("too few dashes", "2eb8aa08aa98-11ea-b4aa73b441d16380", false);
    ("too many dashes", "2eb8-aa08-aa98-11ea-b4aa73b44-1d16380", false);
    ("dashes in the wrong spot", "2eb8aa08aa9811eab4aa73b441d16380----", false);
    ("shifted dashes", "2eb8aa0-8aa98-11e-ab4aa7-3b441d16380", false);
    ("valid version 4", "98d80576-482e-427f-8434-7f86890ab222", true);
    ("valid version 5", "99c17cbb-656f-564a-940f-1a4568f03487", true);
    ("hypothetical version 6", "99c17cbb-656f-664a-940f-1a4568f03487", true);
    ("hypothetical version 15", "99c17cbb-656f-f64a-940f-1a4568f03487", true);
  ]

let test_uuid_draft2019_09_corpus_policy () =
  check_format_cases_with (module Draft2019_09) "uuid" uuid_corpus_policy_cases

let test_uuid_draft2020_12_corpus_policy () =
  check_format_cases_with (module Draft2020_12) "uuid" uuid_corpus_policy_cases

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
          Alcotest.test_case "corpus edge cases" `Quick
            test_email_corpus_edge_cases;
          Alcotest.test_case "quoted local escape policy" `Quick
            test_email_quoted_local_escape_policy;
        ] );
      ( "idn-email",
        [
          Alcotest.test_case "unicode valid" `Quick test_idn_email_unicode_valid;
          Alcotest.test_case "invalid domain rejected" `Quick
            test_idn_email_invalid_domain_rejected;
          Alcotest.test_case "idn-email edge cases" `Quick
            test_idn_email_edge_cases;
        ] );
      ( "date-time",
        [
          Alcotest.test_case "date valid leap day" `Quick
            test_date_valid_leap_day;
          Alcotest.test_case "date invalid leap day" `Quick
            test_date_invalid_leap_day;
          Alcotest.test_case "date rejects non-RFC3339 date lexemes" `Quick
            test_date_rejects_non_rfc3339_date_lexemes;
          Alcotest.test_case "time valid leap second" `Quick
            test_time_valid_leap_second;
          Alcotest.test_case "time invalid leap second" `Quick
            test_time_invalid_leap_second;
          Alcotest.test_case "time rejects non-RFC3339 seconds lexemes" `Quick
            test_time_rejects_non_rfc3339_seconds_lexemes;
          Alcotest.test_case "Draft03 legacy time policy" `Quick
            test_draft03_time_legacy_policy;
          Alcotest.test_case "datetime valid" `Quick test_datetime_valid;
          Alcotest.test_case "datetime invalid" `Quick test_datetime_invalid;
          Alcotest.test_case "datetime rejects non-RFC3339 date lexemes" `Quick
            test_datetime_rejects_non_rfc3339_date_lexemes;
          Alcotest.test_case "datetime rejects non-RFC3339 seconds lexemes"
            `Quick test_datetime_rejects_non_rfc3339_seconds_lexemes;
          Alcotest.test_case "datetime leap second date policy" `Quick
            test_datetime_leap_second_date_policy;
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
          Alcotest.test_case "uri authority IP-literal cases" `Quick
            test_uri_authority_ip_literal_cases;
          Alcotest.test_case "uri raw bracket cases" `Quick
            test_uri_raw_bracket_cases;
          Alcotest.test_case "uri-reference relative valid" `Quick
            test_uri_reference_relative_valid;
          Alcotest.test_case "uri-reference bad percent rejected" `Quick
            test_uri_reference_bad_percent_rejected;
          Alcotest.test_case "uri-reference authority IP-literal cases" `Quick
            test_uri_reference_authority_ip_literal_cases;
          Alcotest.test_case "uri-reference path and bracket cases" `Quick
            test_uri_reference_path_and_bracket_cases;
          Alcotest.test_case "iri valid unicode" `Quick test_iri_valid_unicode;
          Alcotest.test_case "iri space rejected" `Quick test_iri_space_rejected;
          Alcotest.test_case "iri authority IP-literal cases" `Quick
            test_iri_authority_ip_literal_cases;
          Alcotest.test_case "iri invalid ASCII delimiters" `Quick
            test_iri_invalid_ascii_delimiters;
          Alcotest.test_case "iri-reference relative valid" `Quick
            test_iri_reference_relative_valid;
          Alcotest.test_case "iri-reference authority IP-literal cases" `Quick
            test_iri_reference_authority_ip_literal_cases;
          Alcotest.test_case "iri-reference path and delimiter cases" `Quick
            test_iri_reference_path_and_delimiter_cases;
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
          Alcotest.test_case "draft2019-09 uuid corpus policy" `Quick
            test_uuid_draft2019_09_corpus_policy;
          Alcotest.test_case "draft2020-12 uuid corpus policy" `Quick
            test_uuid_draft2020_12_corpus_policy;
        ] );
      ( "keyword policy",
        [
          Alcotest.test_case "unknown format ignored" `Quick
            test_unknown_format_ignored;
          Alcotest.test_case "non-string ignored" `Quick
            test_format_ignores_non_strings;
        ] );
    ]
