(** Format validators: email, idn-email.

    The validator accepts the modern, useful RFC 5322 mailbox surface: dot-atom
    local parts, quoted local parts, DNS hostnames, and IP domain literals.
    [idn-email] extends the local part and domain to UTF-8/IDNA. *)

let is_ascii s = String.for_all (fun c -> Char.code c < 128) s

let is_ascii_atext = function
  | 'A' .. 'Z'
  | 'a' .. 'z'
  | '0' .. '9'
  | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '/' | '=' | '?' | '^'
  | '_' | '`' | '{' | '|' | '}' | '~' ->
      true
  | _ -> false

let is_local_atom_char ~allow_utf8 c =
  is_ascii_atext c || (allow_utf8 && Char.code c >= 128)

let check_dot_atom ~allow_utf8 s =
  let len = String.length s in
  len > 0
  && s.[0] <> '.'
  && s.[len - 1] <> '.'
  && (not (String.contains s ' '))
  && List.for_all
       (fun atom ->
         String.length atom > 0
         && String.for_all (is_local_atom_char ~allow_utf8) atom)
       (String.split_on_char '.' s)

let is_quoted_local_char ~allow_utf8 c =
  let code = Char.code c in
  (code >= 32 && code < 127) || (allow_utf8 && code >= 128)

let check_quoted_local ~allow_utf8 s =
  let len = String.length s in
  if len < 2 || s.[0] <> '"' || s.[len - 1] <> '"' then false
  else
    let rec loop i =
      if i = len - 1 then true
      else
        let c = s.[i] in
        if c = '\\' then
          i + 1 < len - 1
          && is_quoted_local_char ~allow_utf8 s.[i + 1]
          && loop (i + 2)
        else if c = '"' then false
        else is_quoted_local_char ~allow_utf8 c && loop (i + 1)
    in
    loop 1

let find_mailbox_at s =
  let len = String.length s in
  let rec loop i in_quote escaped found =
    if i = len then found
    else
      let c = s.[i] in
      if escaped then loop (i + 1) in_quote false found
      else if in_quote && c = '\\' then loop (i + 1) in_quote true found
      else if c = '"' then loop (i + 1) (not in_quote) false found
      else if c = '@' && not in_quote then
        match found with
        | None -> loop (i + 1) in_quote false (Some i)
        | Some _ -> None
      else loop (i + 1) in_quote false found
  in
  loop 0 false false None

let split_mailbox s =
  match find_mailbox_at s with
  | None -> None
  | Some at ->
      let local = String.sub s 0 at in
      let domain = String.sub s (at + 1) (String.length s - at - 1) in
      Some (local, domain)

let check_local ~allow_utf8 local =
  let len = String.length local in
  len > 0 && len <= 64
  && (not (String.contains local '<'))
  && (not (String.contains local '>'))
  && (allow_utf8 || is_ascii local)
  && (check_dot_atom ~allow_utf8 local || check_quoted_local ~allow_utf8 local)

let strip_domain_literal domain =
  let len = String.length domain in
  if len >= 2 && domain.[0] = '[' && domain.[len - 1] = ']' then
    Some (String.sub domain 1 (len - 2))
  else None

let check_domain_literal inner =
  let ipv6_prefix = "IPv6:" in
  let prefix_len = String.length ipv6_prefix in
  if
    String.length inner > prefix_len
    && String.sub inner 0 prefix_len = ipv6_prefix
  then
    Fmt_ip.check_ipv6
      (String.sub inner prefix_len (String.length inner - prefix_len))
  else Fmt_ip.check_ipv4 inner

let check_domain ~allow_idn domain =
  let len = String.length domain in
  len > 0 && len <= 253
  && (not (String.contains domain '<'))
  && (not (String.contains domain '>'))
  &&
  match strip_domain_literal domain with
  | Some inner -> check_domain_literal inner
  | None ->
      if allow_idn then Fmt_hostname.check_idn_hostname domain
      else is_ascii domain && Fmt_hostname.check_hostname domain

let check_mailbox ~allow_utf8_domain ~allow_utf8_local s =
  match split_mailbox s with
  | None -> false
  | Some (local, domain) ->
      check_local ~allow_utf8:allow_utf8_local local
      && check_domain ~allow_idn:allow_utf8_domain domain

let check_email s =
  check_mailbox ~allow_utf8_domain:false ~allow_utf8_local:false s

let check_idn_email s =
  check_mailbox ~allow_utf8_domain:true ~allow_utf8_local:true s
