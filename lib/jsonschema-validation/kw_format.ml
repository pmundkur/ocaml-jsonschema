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

let check_draft03_regex s =
  (not (contains_sub s "(?<=" || contains_sub s "(?<!"))
  && Fmt_regex.check_regex s

let check_draft03_time s =
  let len = String.length s in
  if len < 8 || s.[2] <> ':' || s.[5] <> ':' then false
  else
    try
      let h = int_of_string (String.sub s 0 2) in
      let m = int_of_string (String.sub s 3 2) in
      let sec = String.sub s 6 (len - 6) in
      let sec_f = float_of_string sec in
      h >= 0 && h <= 23 && m >= 0 && m <= 59 && sec_f >= 0.0 && sec_f < 60.0
    with _ -> false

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
