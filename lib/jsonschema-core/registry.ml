(** Schema registry — stores and resolves schemas by URI. *)

type validator = Yojson.Safe.t -> Json_pointer.t -> Error.t list
type retriever = Uri.t -> Yojson.Safe.t option

type schema_dialect = {
  id_keyword : string;
  anchor_keyword : string option;
  dynamic_anchor_keyword : string option;
  schema_keywords : string list;
  schema_map_keywords : string list;
  schema_array_keywords : string list;
  schema_or_array_keywords : string list;
  schema_or_dep_keywords : string list;
}

type schema_dialect_selector = schema_dialect -> Yojson.Safe.t -> schema_dialect

type schema_resource = {
  path : Json_pointer.t;
  schema_uri : string;
  schema : Yojson.Safe.t;
}

type compile_state =
  | Compiling of (validator -> unit) list ref
  | Compiled of validator

type t = {
  raw : (string, Yojson.Safe.t) Hashtbl.t;
  base_context : (string, Uri.t) Hashtbl.t;
  path_context : (string, Json_pointer.t) Hashtbl.t;
  dynamic_anchors : (string, (string * Uri.t) list) Hashtbl.t;
  dynamic_anchor_uris : (string, unit) Hashtbl.t;
  state : (string, compile_state) Hashtbl.t;
  schema_dialect : schema_dialect;
  schema_dialect_selector : schema_dialect_selector;
  retriever : retriever option;
}

let uri_key uri = Uri.to_string (Uri_util.without_fragment uri)

let draft03_schema_dialect =
  {
    id_keyword = "id";
    anchor_keyword = None;
    dynamic_anchor_keyword = None;
    schema_keywords = [ "additionalItems"; "additionalProperties" ];
    schema_map_keywords = [ "properties"; "patternProperties"; "definitions" ];
    schema_array_keywords = [];
    schema_or_array_keywords = [ "items"; "extends" ];
    schema_or_dep_keywords = [ "dependencies" ];
  }

let draft04_schema_dialect =
  {
    id_keyword = "id";
    anchor_keyword = None;
    dynamic_anchor_keyword = None;
    schema_keywords = [ "additionalItems"; "additionalProperties"; "not" ];
    schema_map_keywords = [ "properties"; "patternProperties"; "definitions" ];
    schema_array_keywords = [ "allOf"; "anyOf"; "oneOf" ];
    schema_or_array_keywords = [ "items" ];
    schema_or_dep_keywords = [ "dependencies" ];
  }

let draft06_schema_dialect =
  {
    id_keyword = "$id";
    anchor_keyword = None;
    dynamic_anchor_keyword = None;
    schema_keywords =
      [
        "additionalItems";
        "additionalProperties";
        "contains";
        "not";
        "propertyNames";
      ];
    schema_map_keywords = [ "properties"; "patternProperties"; "definitions" ];
    schema_array_keywords = [ "allOf"; "anyOf"; "oneOf" ];
    schema_or_array_keywords = [ "items" ];
    schema_or_dep_keywords = [ "dependencies" ];
  }

let draft07_schema_dialect =
  {
    draft06_schema_dialect with
    schema_keywords =
      [
        "additionalItems";
        "additionalProperties";
        "contains";
        "if";
        "then";
        "else";
        "not";
        "propertyNames";
      ];
  }

let draft2019_09_schema_dialect =
  {
    id_keyword = "$id";
    anchor_keyword = Some "$anchor";
    dynamic_anchor_keyword = None;
    schema_keywords =
      [
        "additionalItems";
        "additionalProperties";
        "contains";
        "if";
        "then";
        "else";
        "not";
        "propertyNames";
        "unevaluatedItems";
        "unevaluatedProperties";
      ];
    schema_map_keywords = [ "properties"; "patternProperties"; "$defs" ];
    schema_array_keywords = [ "allOf"; "anyOf"; "oneOf" ];
    schema_or_array_keywords = [ "items" ];
    schema_or_dep_keywords = [ "dependencies"; "dependentSchemas" ];
  }

let draft2020_12_schema_dialect =
  {
    id_keyword = "$id";
    anchor_keyword = Some "$anchor";
    dynamic_anchor_keyword = Some "$dynamicAnchor";
    schema_keywords =
      [
        "additionalProperties";
        "contains";
        "if";
        "then";
        "else";
        "items";
        "not";
        "propertyNames";
        "unevaluatedItems";
        "unevaluatedProperties";
      ];
    schema_map_keywords = [ "properties"; "patternProperties"; "$defs" ];
    schema_array_keywords = [ "allOf"; "anyOf"; "oneOf"; "prefixItems" ];
    schema_or_array_keywords = [];
    schema_or_dep_keywords = [ "dependentSchemas" ];
  }

let strip_trailing_hash s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '#' then String.sub s 0 (len - 1) else s

let schema_uri = function
  | `Assoc pairs -> (
      match List.assoc_opt "$schema" pairs with
      | Some (`String uri) -> Some (strip_trailing_hash uri)
      | _ -> None)
  | _ -> None

let standard_schema_dialect_selector current schema_json =
  match schema_uri schema_json with
  | Some
      ( "http://json-schema.org/draft-03/schema"
      | "https://json-schema.org/draft-03/schema" ) ->
      draft03_schema_dialect
  | Some
      ( "http://json-schema.org/draft-04/schema"
      | "https://json-schema.org/draft-04/schema" ) ->
      draft04_schema_dialect
  | Some
      ( "http://json-schema.org/draft-06/schema"
      | "https://json-schema.org/draft-06/schema" ) ->
      draft06_schema_dialect
  | Some
      ( "http://json-schema.org/draft-07/schema"
      | "https://json-schema.org/draft-07/schema" ) ->
      draft07_schema_dialect
  | Some
      ( "http://json-schema.org/draft/2019-09/schema"
      | "https://json-schema.org/draft/2019-09/schema" ) ->
      draft2019_09_schema_dialect
  | Some
      ( "http://json-schema.org/draft/2020-12/schema"
      | "https://json-schema.org/draft/2020-12/schema" ) ->
      draft2020_12_schema_dialect
  | _ -> current

let create ?(schema_dialect = draft07_schema_dialect)
    ?(schema_dialect_selector = fun current _ -> current) ?retriever () =
  {
    raw = Hashtbl.create 64;
    base_context = Hashtbl.create 64;
    path_context = Hashtbl.create 64;
    dynamic_anchors = Hashtbl.create 64;
    dynamic_anchor_uris = Hashtbl.create 64;
    state = Hashtbl.create 64;
    schema_dialect;
    schema_dialect_selector;
    retriever;
  }

let register_dynamic_anchor t ~resource_uri name anchor_uri =
  let resource_key = uri_key resource_uri in
  let anchors =
    Hashtbl.find_opt t.dynamic_anchors resource_key
    |> Option.value ~default:[]
    |> List.filter (fun (existing, _) -> existing <> name)
  in
  Hashtbl.replace t.dynamic_anchors resource_key
    (anchors @ [ (name, anchor_uri) ]);
  Hashtbl.replace t.dynamic_anchor_uris (Uri.to_string anchor_uri) ()

let has_string_member name pairs =
  match List.assoc_opt name pairs with Some (`String _) -> true | _ -> false

let error_at path keyword message =
  Error.make ~instance_path:path ~schema_path:path ~keyword message

let uri_of_string_opt s = try Some (Uri.of_string s) with _ -> None

let schema_uri_keyword_errors path value =
  let keyword_path = Json_pointer.append path "$schema" in
  match value with
  | `String uri_str -> (
      match uri_of_string_opt uri_str with
      | None -> [ error_at keyword_path "$schema" "$schema must be a URI" ]
      | Some uri ->
          let scheme_error =
            match Uri.scheme uri with
            | Some scheme when scheme <> "" -> []
            | _ ->
                [
                  error_at keyword_path "$schema"
                    "$schema URI must contain a scheme";
                ]
          in
          let normalized = Uri.to_string (Uri_util.normalize uri) in
          let normalization_error =
            if normalized = uri_str then []
            else
              [
                error_at keyword_path "$schema" "$schema URI must be normalized";
              ]
          in
          scheme_error @ normalization_error)
  | _ -> [ error_at keyword_path "$schema" "$schema must be a URI string" ]

let rec collect_schema_keyword_errors ~schema_dialect ~schema_dialect_selector
    ~path (json : Yojson.Safe.t) =
  match json with
  | `Assoc pairs ->
      let selected_dialect = schema_dialect_selector schema_dialect json in
      let is_resource_boundary =
        path = Json_pointer.empty
        || has_string_member schema_dialect.id_keyword pairs
        || has_string_member selected_dialect.id_keyword pairs
      in
      let schema_dialect =
        if is_resource_boundary then selected_dialect else schema_dialect
      in
      let own_errors =
        match List.assoc_opt "$schema" pairs with
        | Some value ->
            let placement_errors =
              if is_resource_boundary then []
              else
                [
                  error_at
                    (Json_pointer.append path "$schema")
                    "$schema" "$schema must not appear in an ordinary subschema";
                ]
            in
            placement_errors @ schema_uri_keyword_errors path value
        | None -> []
      in
      let child_errors =
        List.concat_map
          (fun (k, v) ->
            let keyword_path = Json_pointer.append path k in
            if List.mem k schema_dialect.schema_keywords then
              collect_schema_keyword_errors ~schema_dialect
                ~schema_dialect_selector ~path:keyword_path v
            else if List.mem k schema_dialect.schema_map_keywords then
              match v with
              | `Assoc props ->
                  List.concat_map
                    (fun (name, sv) ->
                      collect_schema_keyword_errors ~schema_dialect
                        ~schema_dialect_selector
                        ~path:(Json_pointer.append keyword_path name)
                        sv)
                    props
              | _ -> []
            else if List.mem k schema_dialect.schema_array_keywords then
              match v with
              | `List items ->
                  List.mapi
                    (fun index sv ->
                      collect_schema_keyword_errors ~schema_dialect
                        ~schema_dialect_selector
                        ~path:
                          (Json_pointer.append keyword_path
                             (string_of_int index))
                        sv)
                    items
                  |> List.concat
              | _ -> []
            else if List.mem k schema_dialect.schema_or_array_keywords then
              match v with
              | `List items ->
                  List.mapi
                    (fun index sv ->
                      collect_schema_keyword_errors ~schema_dialect
                        ~schema_dialect_selector
                        ~path:
                          (Json_pointer.append keyword_path
                             (string_of_int index))
                        sv)
                    items
                  |> List.concat
              | _ ->
                  collect_schema_keyword_errors ~schema_dialect
                    ~schema_dialect_selector ~path:keyword_path v
            else if List.mem k schema_dialect.schema_or_dep_keywords then
              match v with
              | `Assoc deps ->
                  List.concat_map
                    (fun (name, dv) ->
                      match dv with
                      | `Assoc _ | `Bool _ ->
                          collect_schema_keyword_errors ~schema_dialect
                            ~schema_dialect_selector
                            ~path:(Json_pointer.append keyword_path name)
                            dv
                      | _ -> [])
                    deps
              | _ -> []
            else [])
          pairs
      in
      own_errors @ child_errors
  | _ -> []

let validate_schema_keywords ~schema_dialect ~schema_dialect_selector schema =
  collect_schema_keyword_errors ~schema_dialect ~schema_dialect_selector
    ~path:Json_pointer.empty schema

let rec collect_schema_resources_with_schema_uri ~schema_dialect
    ~schema_dialect_selector ~path (json : Yojson.Safe.t) =
  match json with
  | `Assoc pairs ->
      let selected_dialect = schema_dialect_selector schema_dialect json in
      let is_resource_boundary =
        path = Json_pointer.empty
        || has_string_member schema_dialect.id_keyword pairs
        || has_string_member selected_dialect.id_keyword pairs
      in
      let schema_dialect =
        if is_resource_boundary then selected_dialect else schema_dialect
      in
      let own_resource =
        match (is_resource_boundary, List.assoc_opt "$schema" pairs) with
        | true, Some (`String schema_uri) ->
            [ { path; schema_uri; schema = json } ]
        | _ -> []
      in
      let child_resources =
        List.concat_map
          (fun (k, v) ->
            let keyword_path = Json_pointer.append path k in
            if List.mem k schema_dialect.schema_keywords then
              collect_schema_resources_with_schema_uri ~schema_dialect
                ~schema_dialect_selector ~path:keyword_path v
            else if List.mem k schema_dialect.schema_map_keywords then
              match v with
              | `Assoc props ->
                  List.concat_map
                    (fun (name, sv) ->
                      collect_schema_resources_with_schema_uri ~schema_dialect
                        ~schema_dialect_selector
                        ~path:(Json_pointer.append keyword_path name)
                        sv)
                    props
              | _ -> []
            else if List.mem k schema_dialect.schema_array_keywords then
              match v with
              | `List items ->
                  List.mapi
                    (fun index sv ->
                      collect_schema_resources_with_schema_uri ~schema_dialect
                        ~schema_dialect_selector
                        ~path:
                          (Json_pointer.append keyword_path
                             (string_of_int index))
                        sv)
                    items
                  |> List.concat
              | _ -> []
            else if List.mem k schema_dialect.schema_or_array_keywords then
              match v with
              | `List items ->
                  List.mapi
                    (fun index sv ->
                      collect_schema_resources_with_schema_uri ~schema_dialect
                        ~schema_dialect_selector
                        ~path:
                          (Json_pointer.append keyword_path
                             (string_of_int index))
                        sv)
                    items
                  |> List.concat
              | _ ->
                  collect_schema_resources_with_schema_uri ~schema_dialect
                    ~schema_dialect_selector ~path:keyword_path v
            else if List.mem k schema_dialect.schema_or_dep_keywords then
              match v with
              | `Assoc deps ->
                  List.concat_map
                    (fun (name, dv) ->
                      match dv with
                      | `Assoc _ | `Bool _ ->
                          collect_schema_resources_with_schema_uri
                            ~schema_dialect ~schema_dialect_selector
                            ~path:(Json_pointer.append keyword_path name)
                            dv
                      | _ -> [])
                    deps
              | _ -> []
            else [])
          pairs
      in
      own_resource @ child_resources
  | _ -> []

let schema_resources_with_schema_uri ~schema_dialect ~schema_dialect_selector
    schema =
  collect_schema_resources_with_schema_uri ~schema_dialect
    ~schema_dialect_selector ~path:Json_pointer.empty schema

(** Recursively scan a schema for dialect-specific id keywords and register
    sub-schemas. Only traverses keyword values that are schemas for the active
    dialect. *)
let rec index_ids t ~schema_dialect ~base_uri ~path (json : Yojson.Safe.t) =
  match json with
  | `Assoc pairs ->
      let selected_dialect = t.schema_dialect_selector schema_dialect json in
      let schema_dialect =
        if
          path = Json_pointer.empty
          || has_string_member schema_dialect.id_keyword pairs
          || has_string_member selected_dialect.id_keyword pairs
        then selected_dialect
        else schema_dialect
      in
      let new_base =
        match List.assoc_opt schema_dialect.id_keyword pairs with
        | Some (`String id_str) ->
            let id_uri = Uri.of_string id_str in
            let resolved = Uri_util.resolve ~base:base_uri id_uri in
            let key = Uri.to_string resolved in
            Hashtbl.replace t.raw key json;
            Hashtbl.replace t.base_context key base_uri;
            Hashtbl.replace t.path_context key path;
            if Uri_util.fragment id_uri <> None && Uri.path id_uri = "" then
              base_uri
            else Uri_util.without_fragment resolved
        | _ -> base_uri
      in
      let register_anchor anchor_keyword =
        match List.assoc_opt anchor_keyword pairs with
        | Some (`String anchor) ->
            let anchor_uri = Uri.with_fragment new_base (Some anchor) in
            let key = Uri.to_string anchor_uri in
            let base_context =
              match List.assoc_opt schema_dialect.id_keyword pairs with
              | Some (`String _) -> base_uri
              | _ -> new_base
            in
            Hashtbl.replace t.raw key json;
            Hashtbl.replace t.base_context key base_context;
            Hashtbl.replace t.path_context key path
        | _ -> ()
      in
      (match schema_dialect.anchor_keyword with
      | Some anchor_keyword -> register_anchor anchor_keyword
      | None -> ());
      (match schema_dialect.dynamic_anchor_keyword with
      | Some anchor_keyword -> (
          register_anchor anchor_keyword;
          match List.assoc_opt anchor_keyword pairs with
          | Some (`String anchor) ->
              let anchor_uri = Uri.with_fragment new_base (Some anchor) in
              register_dynamic_anchor t ~resource_uri:new_base anchor anchor_uri
          | _ -> ())
      | None -> ());
      List.iter
        (fun (k, v) ->
          let keyword_path = Json_pointer.append path k in
          if List.mem k schema_dialect.schema_keywords then
            index_ids t ~schema_dialect ~base_uri:new_base ~path:keyword_path v
          else if List.mem k schema_dialect.schema_map_keywords then
            match v with
            | `Assoc props ->
                List.iter
                  (fun (name, sv) ->
                    index_ids t ~schema_dialect ~base_uri:new_base
                      ~path:(Json_pointer.append keyword_path name)
                      sv)
                  props
            | _ -> ()
          else if List.mem k schema_dialect.schema_array_keywords then
            match v with
            | `List items ->
                List.iteri
                  (fun index sv ->
                    index_ids t ~schema_dialect ~base_uri:new_base
                      ~path:
                        (Json_pointer.append keyword_path (string_of_int index))
                      sv)
                  items
            | _ -> ()
          else if List.mem k schema_dialect.schema_or_array_keywords then
            match v with
            | `List items ->
                List.iteri
                  (fun index sv ->
                    index_ids t ~schema_dialect ~base_uri:new_base
                      ~path:
                        (Json_pointer.append keyword_path (string_of_int index))
                      sv)
                  items
            | _ ->
                index_ids t ~schema_dialect ~base_uri:new_base
                  ~path:keyword_path v
          else if List.mem k schema_dialect.schema_or_dep_keywords then
            match v with
            | `Assoc deps ->
                List.iter
                  (fun (name, dv) ->
                    match dv with
                    | `Assoc _ | `Bool _ ->
                        index_ids t ~schema_dialect ~base_uri:new_base
                          ~path:(Json_pointer.append keyword_path name)
                          dv
                    | _ -> ())
                  deps
            | _ -> ()
          else if k = "$ref" then ()
          else ())
        pairs
  | _ -> ()

let add t uri json =
  let base_key = uri_key uri in
  Hashtbl.replace t.raw base_key json;
  Hashtbl.replace t.base_context base_key (Uri_util.without_fragment uri);
  Hashtbl.replace t.path_context base_key Json_pointer.empty;
  index_ids t ~schema_dialect:t.schema_dialect
    ~base_uri:(Uri_util.without_fragment uri)
    ~path:Json_pointer.empty json

let resolve_raw t uri =
  let frag = Uri_util.fragment uri in
  let base = Uri_util.without_fragment uri in
  let base_key = Uri.to_string base in
  (* Try exact URI (with fragment for named anchors) *)
  let full_key = Uri.to_string uri in
  match Hashtbl.find_opt t.raw full_key with
  | Some _ as found -> found
  | None -> (
      (* Try base document + JSON Pointer fragment *)
      let doc =
        match Hashtbl.find_opt t.raw base_key with
        | Some _ as found -> found
        | None -> (
            (* Call retriever with base URI (without fragment). *)
            match t.retriever with
            | Some f -> (
                let result = f base in
                match result with
                | Some json ->
                    Hashtbl.replace t.raw base_key json;
                    Hashtbl.replace t.base_context base_key base;
                    Hashtbl.replace t.path_context base_key Json_pointer.empty;
                    (* Index the fetched document so its draft-specific identifiers are known. *)
                    index_ids t ~schema_dialect:t.schema_dialect ~base_uri:base
                      ~path:Json_pointer.empty json;
                    Some json
                | None -> None)
            | None -> None)
      in
      match (doc, frag) with
      | Some doc, Some frag when frag <> "" && frag.[0] = '/' -> (
          (* JSON Pointer fragment *)
          match Json_pointer.of_string frag with
          | Ok ptr -> Json_pointer.resolve ptr doc
          | Error _ -> None)
      (* Empty fragment or no fragment = whole document. *)
      | (Some _ as found), (None | Some "") -> found
      | Some _, Some _ -> Hashtbl.find_opt t.raw full_key
      | None, _ -> None)

(** Walk a JSON Pointer path, tracking draft-specific identifier changes along
    the way. *)
let pointer_array_index_in_bounds token length =
  let token_len = String.length token in
  if length = 0 || token_len = 0 then None
  else if token_len > 1 && token.[0] = '0' then None
  else
    let max_index = length - 1 in
    let rec loop acc i =
      if i = token_len then Some acc
      else
        match token.[i] with
        | '0' .. '9' as c ->
            let digit = Char.code c - Char.code '0' in
            if acc > (max_index - digit) / 10 then None
            else loop ((acc * 10) + digit) (i + 1)
        | _ -> None
    in
    loop 0 0

let resolve_pointer_with_base t ~base_uri ptr doc =
  let rec walk base_uri json path =
    match path with
    | [] -> Some (json, base_uri)
    | token :: rest -> (
        let base_uri =
          match json with
          | `Assoc pairs -> (
              match List.assoc_opt t.schema_dialect.id_keyword pairs with
              | Some (`String id_str) ->
                  let id_uri = Uri.of_string id_str in
                  if Uri_util.fragment id_uri <> None && Uri.path id_uri = ""
                  then base_uri
                  else
                    Uri_util.without_fragment
                      (Uri_util.resolve ~base:base_uri id_uri)
              | _ -> base_uri)
          | _ -> base_uri
        in
        match json with
        | `Assoc pairs -> (
            match List.assoc_opt token pairs with
            | Some child -> walk base_uri child rest
            | None -> None)
        | `List items -> (
            match pointer_array_index_in_bounds token (List.length items) with
            | Some i -> walk base_uri (List.nth items i) rest
            | _ -> None)
        | _ -> None)
  in
  walk base_uri doc ptr

let resolve_with_base_and_path t uri =
  let frag = Uri_util.fragment uri in
  let base = Uri_util.without_fragment uri in
  let base_key = Uri.to_string base in
  (* Try exact URI first (named anchors) *)
  let full_key = Uri.to_string uri in
  match Hashtbl.find_opt t.raw full_key with
  | Some json ->
      let base_context =
        Hashtbl.find_opt t.base_context full_key |> Option.value ~default:base
      in
      let path =
        Hashtbl.find_opt t.path_context full_key
        |> Option.value ~default:Json_pointer.empty
      in
      Some (json, base_context, path)
  | None -> (
      let doc =
        match Hashtbl.find_opt t.raw base_key with
        | Some json ->
            let base_context =
              Hashtbl.find_opt t.base_context base_key
              |> Option.value ~default:base
            in
            Some (json, base_context)
        | None -> (
            match t.retriever with
            | Some f -> (
                match f base with
                | Some json ->
                    Hashtbl.replace t.raw base_key json;
                    Hashtbl.replace t.base_context base_key base;
                    Hashtbl.replace t.path_context base_key Json_pointer.empty;
                    index_ids t ~schema_dialect:t.schema_dialect ~base_uri:base
                      ~path:Json_pointer.empty json;
                    Some (json, base)
                | None -> None)
            | None -> None)
      in
      match (doc, frag) with
      | Some (doc, base_context), Some frag when frag <> "" && frag.[0] = '/'
        -> (
          match Json_pointer.of_string frag with
          | Ok ptr ->
              Option.map
                (fun (json, base_context) -> (json, base_context, ptr))
                (resolve_pointer_with_base t ~base_uri:base_context ptr doc)
          | Error _ -> None)
      | Some (json, base_context), (None | Some "") ->
          let path =
            Hashtbl.find_opt t.path_context base_key
            |> Option.value ~default:Json_pointer.empty
          in
          Some (json, base_context, path)
      | Some _, Some _ -> (
          match Hashtbl.find_opt t.raw full_key with
          | Some json ->
              let base_context =
                Hashtbl.find_opt t.base_context full_key
                |> Option.value ~default:base
              in
              let path =
                Hashtbl.find_opt t.path_context full_key
                |> Option.value ~default:Json_pointer.empty
              in
              Some (json, base_context, path)
          | None -> None)
      | _ -> None)

let resolve_with_base t uri =
  Option.map
    (fun (json, base_context, _) -> (json, base_context))
    (resolve_with_base_and_path t uri)

let dynamic_anchors_for_resource t uri =
  let key = uri_key uri in
  Hashtbl.find_opt t.dynamic_anchors key |> Option.value ~default:[]

let is_dynamic_anchor_uri t uri =
  Hashtbl.mem t.dynamic_anchor_uris (Uri.to_string uri)

let set_compiled t uri v =
  let key = Uri.to_string uri in
  let callbacks =
    match Hashtbl.find_opt t.state key with
    | Some (Compiling cbs) -> !cbs
    | _ -> []
  in
  Hashtbl.replace t.state key (Compiled v);
  List.iter (fun cb -> cb v) callbacks

let get_compiled t uri =
  let key = Uri.to_string uri in
  match Hashtbl.find_opt t.state key with
  | Some (Compiled v) -> Some v
  | _ -> None

let is_compiling t uri =
  let key = Uri.to_string uri in
  match Hashtbl.find_opt t.state key with
  | Some (Compiling _) -> true
  | _ -> false

let mark_compiling t uri =
  let key = Uri.to_string uri in
  Hashtbl.replace t.state key (Compiling (ref []))

let on_compiled t uri cb =
  let key = Uri.to_string uri in
  match Hashtbl.find_opt t.state key with
  | Some (Compiling cbs) -> cbs := cb :: !cbs
  | _ -> ()
