(** Keyword: format (spec §7).

    Dispatches to format-specific validators. Only validates when
    format_assertion=true in config. *)

open Jsonschema_core

type validator = string -> bool
type table = (string * validator) list

let is_hex c =
  ('0' <= c && c <= '9') || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')

let css_color_names =
  [
    "aliceblue";
    "antiquewhite";
    "aqua";
    "aquamarine";
    "azure";
    "beige";
    "bisque";
    "black";
    "blanchedalmond";
    "blue";
    "blueviolet";
    "brown";
    "burlywood";
    "cadetblue";
    "chartreuse";
    "chocolate";
    "coral";
    "cornflowerblue";
    "cornsilk";
    "crimson";
    "cyan";
    "darkblue";
    "darkcyan";
    "darkgoldenrod";
    "darkgray";
    "darkgreen";
    "darkgrey";
    "darkkhaki";
    "darkmagenta";
    "darkolivegreen";
    "darkorange";
    "darkorchid";
    "darkred";
    "darksalmon";
    "darkseagreen";
    "darkslateblue";
    "darkslategray";
    "darkslategrey";
    "darkturquoise";
    "darkviolet";
    "deeppink";
    "deepskyblue";
    "dimgray";
    "dimgrey";
    "dodgerblue";
    "firebrick";
    "floralwhite";
    "forestgreen";
    "fuchsia";
    "gainsboro";
    "ghostwhite";
    "gold";
    "goldenrod";
    "gray";
    "green";
    "greenyellow";
    "grey";
    "honeydew";
    "hotpink";
    "indianred";
    "indigo";
    "ivory";
    "khaki";
    "lavender";
    "lavenderblush";
    "lawngreen";
    "lemonchiffon";
    "lightblue";
    "lightcoral";
    "lightcyan";
    "lightgoldenrodyellow";
    "lightgray";
    "lightgreen";
    "lightgrey";
    "lightpink";
    "lightsalmon";
    "lightseagreen";
    "lightskyblue";
    "lightslategray";
    "lightslategrey";
    "lightsteelblue";
    "lightyellow";
    "lime";
    "limegreen";
    "linen";
    "magenta";
    "maroon";
    "mediumaquamarine";
    "mediumblue";
    "mediumorchid";
    "mediumpurple";
    "mediumseagreen";
    "mediumslateblue";
    "mediumspringgreen";
    "mediumturquoise";
    "mediumvioletred";
    "midnightblue";
    "mintcream";
    "mistyrose";
    "moccasin";
    "navajowhite";
    "navy";
    "oldlace";
    "olive";
    "olivedrab";
    "orange";
    "orangered";
    "orchid";
    "palegoldenrod";
    "palegreen";
    "paleturquoise";
    "palevioletred";
    "papayawhip";
    "peachpuff";
    "peru";
    "pink";
    "plum";
    "powderblue";
    "purple";
    "rebeccapurple";
    "red";
    "rosybrown";
    "royalblue";
    "saddlebrown";
    "salmon";
    "sandybrown";
    "seagreen";
    "seashell";
    "sienna";
    "silver";
    "skyblue";
    "slateblue";
    "slategray";
    "slategrey";
    "snow";
    "springgreen";
    "steelblue";
    "tan";
    "teal";
    "thistle";
    "tomato";
    "turquoise";
    "violet";
    "wheat";
    "white";
    "whitesmoke";
    "yellow";
    "yellowgreen";
  ]

let check_css_color s =
  let len = String.length s in
  if len > 0 && s.[0] = '#' then
    (len = 4 || len = 7) && String.for_all is_hex (String.sub s 1 (len - 1))
  else List.mem (String.lowercase_ascii s) css_color_names

let contains_sub s sub =
  let s_len = String.length s in
  let sub_len = String.length sub in
  let rec loop i =
    if sub_len = 0 then true
    else if i + sub_len > s_len then false
    else if String.sub s i sub_len = sub then true
    else loop (i + 1)
  in
  loop 0

let is_digit c = c >= '0' && c <= '9'

let parse_two_digits s i =
  if i + 1 >= String.length s then None
  else if is_digit s.[i] && is_digit s.[i + 1] then
    Some
      (((Char.code s.[i] - Char.code '0') * 10)
      + Char.code s.[i + 1]
      - Char.code '0')
  else None

let check_draft03_secfrac s i =
  let len = String.length s in
  if i = len then true
  else if s.[i] <> '.' || i + 1 = len then false
  else
    let rec loop j = if j = len then true else is_digit s.[j] && loop (j + 1) in
    loop (i + 1)

let check_draft03_regex s =
  (not (contains_sub s "(?<=" || contains_sub s "(?<!"))
  && Fmt_regex.check_regex s

let check_draft03_time s =
  let len = String.length s in
  if len < 8 || s.[2] <> ':' || s.[5] <> ':' then false
  else
    match
      (parse_two_digits s 0, parse_two_digits s 3, parse_two_digits s 6)
    with
    | Some h, Some m, Some sec ->
        h <= 23 && m <= 59 && sec < 60 && check_draft03_secfrac s 8
    | _ -> false

let compile_format_with (validators : table) : Compiler.keyword_compiler =
  {
    keyword = "format";
    compile =
      (fun ctx value ->
        if not ctx.config.format_assertion then None
        else
          match value with
          | `String format_name -> (
              match List.assoc_opt format_name validators with
              | Some validator_fn ->
                  Some
                    (fun instance path ->
                      match instance with
                      | `String s ->
                          if validator_fn s then []
                          else
                            [
                              Error.make ~instance_path:path
                                ~schema_path:ctx.schema_path ~keyword:"format"
                                (Printf.sprintf "invalid %s: %s" format_name s);
                            ]
                      | _ -> [])
                  (* format only applies to strings *)
              | None -> None)
          | _ -> None);
  }

let draft06_validators =
  [
    ("date-time", Fmt_datetime.check_datetime);
    ("email", Fmt_email.check_email);
    ("hostname", Fmt_hostname.check_hostname_rfc1123);
    ("ipv4", Fmt_ip.check_ipv4);
    ("ipv6", Fmt_ip.check_ipv6);
    ("uri", Fmt_uri.check_uri);
    ("uri-reference", Fmt_uri.check_uri_reference);
    ("uri-template", Fmt_uri.check_uri_template);
    ("json-pointer", Fmt_pointer.check_json_pointer);
  ]

let draft04_validators =
  [
    ("date-time", Fmt_datetime.check_datetime);
    ("email", Fmt_email.check_email);
    ("hostname", Fmt_hostname.check_hostname_rfc1123);
    ("ipv4", Fmt_ip.check_ipv4);
    ("ipv6", Fmt_ip.check_ipv6);
    ("uri", Fmt_uri.check_uri);
  ]

let draft03_validators =
  [
    ("date-time", Fmt_datetime.check_datetime);
    ("date", Fmt_datetime.check_date);
    ("time", check_draft03_time);
    ("email", Fmt_email.check_email);
    ("host-name", Fmt_hostname.check_hostname_rfc1123);
    ("ip-address", Fmt_ip.check_ipv4);
    ("ipv6", Fmt_ip.check_ipv6);
    ("uri", Fmt_uri.check_uri);
    ("regex", check_draft03_regex);
    ("color", check_css_color);
  ]

let draft07_validators =
  [
    ("date-time", Fmt_datetime.check_datetime);
    ("date", Fmt_datetime.check_date);
    ("time", Fmt_datetime.check_time);
    ("email", Fmt_email.check_email);
    ("idn-email", Fmt_email.check_idn_email);
    ("hostname", Fmt_hostname.check_hostname);
    ("idn-hostname", Fmt_hostname.check_idn_hostname);
    ("ipv4", Fmt_ip.check_ipv4);
    ("ipv6", Fmt_ip.check_ipv6);
    ("uri", Fmt_uri.check_uri);
    ("uri-reference", Fmt_uri.check_uri_reference);
    ("iri", Fmt_uri.check_iri);
    ("iri-reference", Fmt_uri.check_iri_reference);
    ("uri-template", Fmt_uri.check_uri_template);
    ("json-pointer", Fmt_pointer.check_json_pointer);
    ("relative-json-pointer", Fmt_pointer.check_relative_json_pointer);
    ("regex", Fmt_regex.check_regex);
  ]

let newer_validators =
  [ ("duration", Fmt_datetime.check_duration); ("uuid", Fmt_uuid.check_uuid) ]

let draft2019_09_validators = draft07_validators @ newer_validators
let draft2020_12_validators = draft2019_09_validators
let draft06_compilers = [ compile_format_with draft06_validators ]
let draft04_compilers = [ compile_format_with draft04_validators ]
let draft03_compilers = [ compile_format_with draft03_validators ]
let draft07_compilers = [ compile_format_with draft07_validators ]
let draft2019_09_compilers = [ compile_format_with draft2019_09_validators ]
let draft2020_12_compilers = [ compile_format_with draft2020_12_validators ]
