(** JSON Schema validation. *)

open Jsonschema_core
module Draft07_keywords = Draft07
module Draft06_keywords = Draft06
module Draft04_keywords = Draft04
module Draft03_keywords = Draft03
module Draft2019_09_keywords = Draft2019_09
module Draft2020_12_keywords = Draft2020_12

type validator = Registry.validator
type error = Error.t
type output_format = Flag | Basic | Detailed | Verbose

type annotation = {
  keyword : string;
  value : Yojson.Safe.t;
  instance_location : Json_pointer.t;
  schema_location : Json_pointer.t;
  keyword_location : Json_pointer.t;
  absolute_keyword_location : Uri.t option;
}

type output_unit = {
  valid : bool;
  keyword_location : Json_pointer.t;
  absolute_keyword_location : Uri.t option;
  instance_location : Json_pointer.t;
  error : string option;
  annotation : Yojson.Safe.t option;
  errors : output_unit list;
  annotations : output_unit list;
}

type result = {
  valid : bool;
  errors : error list;
  annotations : annotation list;
  output : output_format -> Yojson.Safe.t;
}

type evaluator = {
  validator : validator;
  schema : Yojson.Safe.t;
  base_uri : Uri.t;
  registry : Registry.t;
  config : Compiler.config;
  id_keyword : string;
  draft_rank : int;
  compile_schema : ?base_uri:Uri.t -> Yojson.Safe.t -> validator;
}

module type LAYER = sig
  val compile :
    ?format_assertion:bool ->
    ?base_uri:Uri.t ->
    ?retriever:(Uri.t -> Yojson.Safe.t option) ->
    Yojson.Safe.t ->
    validator

  val validate : validator -> Yojson.Safe.t -> error list
  val is_valid : validator -> Yojson.Safe.t -> bool

  val compile_result :
    ?format_assertion:bool ->
    ?base_uri:Uri.t ->
    ?retriever:(Uri.t -> Yojson.Safe.t option) ->
    Yojson.Safe.t ->
    evaluator

  val evaluate : evaluator -> Yojson.Safe.t -> result

  val validate_schema :
    ?base_uri:Uri.t ->
    ?retriever:(Uri.t -> Yojson.Safe.t option) ->
    Yojson.Safe.t ->
    error list

  val is_valid_schema :
    ?base_uri:Uri.t ->
    ?retriever:(Uri.t -> Yojson.Safe.t option) ->
    Yojson.Safe.t ->
    bool
end

let registry_and_config_with_profile ~schema_dialect ~id_keyword
    ~allow_boolean_schemas ~ref_siblings_apply ~recursive_ref_enabled
    ~recursive_ref_target ~dynamic_ref_enabled ~dynamic_ref_targets
    ~select_config keywords ?(format_assertion = false) ?base_uri ?retriever
    schema_json =
  let reg =
    Registry.create ~schema_dialect
      ~schema_dialect_selector:Registry.standard_schema_dialect_selector
      ?retriever ()
  in
  let base_uri = match base_uri with Some u -> u | None -> Uri.empty in
  Registry.add reg base_uri schema_json;
  let config : Compiler.config =
    {
      keywords;
      format_assertion;
      id_keyword;
      allow_boolean_schemas;
      ref_siblings_apply;
      recursive_ref_enabled;
      recursive_ref_target;
      dynamic_ref_enabled;
      dynamic_ref_targets;
      select_config;
    }
  in
  (reg, config, base_uri)

let compile_with_profile ~schema_dialect ~id_keyword ~allow_boolean_schemas
    ~ref_siblings_apply ~recursive_ref_enabled ~recursive_ref_target
    ~dynamic_ref_enabled ~dynamic_ref_targets ~select_config keywords
    ?format_assertion ?base_uri ?retriever schema_json =
  let reg, config, base_uri =
    registry_and_config_with_profile ~schema_dialect ~id_keyword
      ~allow_boolean_schemas ~ref_siblings_apply ~recursive_ref_enabled
      ~recursive_ref_target ~dynamic_ref_enabled ~dynamic_ref_targets
      ~select_config keywords ?format_assertion ?base_uri ?retriever schema_json
  in
  Compiler.compile config reg ~base_uri schema_json

let compile_draft06 keywords =
  compile_with_profile ~schema_dialect:Registry.draft06_schema_dialect
    ~id_keyword:"$id" ~allow_boolean_schemas:true ~ref_siblings_apply:false
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(fun config _ -> config)
    keywords

let compile_draft04 keywords =
  compile_with_profile ~schema_dialect:Registry.draft04_schema_dialect
    ~id_keyword:"id" ~allow_boolean_schemas:false ~ref_siblings_apply:false
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(fun config _ -> config)
    keywords

let compile_draft03 keywords =
  compile_with_profile ~schema_dialect:Registry.draft03_schema_dialect
    ~id_keyword:"id" ~allow_boolean_schemas:false ~ref_siblings_apply:false
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(fun config _ -> config)
    keywords

let strip_trailing_hash s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '#' then String.sub s 0 (len - 1) else s

let schema_uri = function
  | `Assoc pairs -> (
      match List.assoc_opt "$schema" pairs with
      | Some (`String uri) -> Some (strip_trailing_hash uri)
      | _ -> None)
  | _ -> None

let draft2019_09_select_config ?retriever (config : Compiler.config) schema_json
    =
  match schema_uri schema_json with
  | Some
      ( "http://json-schema.org/draft-07/schema"
      | "https://json-schema.org/draft-07/schema" ) ->
      {
        config with
        keywords = Draft07_keywords.all_keywords;
        ref_siblings_apply = false;
        recursive_ref_enabled = false;
        recursive_ref_target = None;
      }
  | Some "https://json-schema.org/draft/2020-12/schema"
  | Some "http://json-schema.org/draft/2020-12/schema" ->
      {
        config with
        keywords =
          Draft2020_12_keywords.keywords_for_schema
            ~format_assertion:config.format_assertion ?retriever schema_json;
        ref_siblings_apply = true;
        dynamic_ref_enabled = true;
        recursive_ref_enabled = false;
        recursive_ref_target = None;
      }
  | Some "https://json-schema.org/draft/2019-09/schema"
  | Some "http://json-schema.org/draft/2019-09/schema"
  | Some _ ->
      {
        config with
        keywords =
          Draft2019_09_keywords.keywords_for_schema ?retriever schema_json;
      }
  | None -> config

let draft07_select_config ?retriever (config : Compiler.config) schema_json =
  match schema_uri schema_json with
  | Some "https://json-schema.org/draft/2019-09/schema"
  | Some "http://json-schema.org/draft/2019-09/schema" ->
      {
        config with
        keywords =
          Draft2019_09_keywords.keywords_for_schema ?retriever schema_json;
        ref_siblings_apply = true;
        recursive_ref_enabled = true;
        recursive_ref_target = None;
      }
  | Some "https://json-schema.org/draft/2020-12/schema"
  | Some "http://json-schema.org/draft/2020-12/schema" ->
      {
        config with
        keywords =
          Draft2020_12_keywords.keywords_for_schema
            ~format_assertion:config.format_assertion ?retriever schema_json;
        ref_siblings_apply = true;
        dynamic_ref_enabled = true;
        recursive_ref_enabled = false;
        recursive_ref_target = None;
      }
  | _ -> config

let draft2020_12_select_config ?retriever (config : Compiler.config) schema_json
    =
  match schema_uri schema_json with
  | Some
      ( "http://json-schema.org/draft-07/schema"
      | "https://json-schema.org/draft-07/schema" ) ->
      {
        config with
        keywords = Draft07_keywords.all_keywords;
        ref_siblings_apply = false;
        recursive_ref_enabled = false;
        recursive_ref_target = None;
        dynamic_ref_enabled = false;
        dynamic_ref_targets = [];
      }
  | Some "https://json-schema.org/draft/2019-09/schema"
  | Some "http://json-schema.org/draft/2019-09/schema" ->
      {
        config with
        keywords =
          Draft2019_09_keywords.keywords_for_schema ?retriever schema_json;
        ref_siblings_apply = true;
        recursive_ref_enabled = true;
        recursive_ref_target = None;
        dynamic_ref_enabled = false;
        dynamic_ref_targets = [];
      }
  | Some "https://json-schema.org/draft/2020-12/schema"
  | Some "http://json-schema.org/draft/2020-12/schema"
  | Some _ ->
      {
        config with
        keywords =
          Draft2020_12_keywords.keywords_for_schema
            ~format_assertion:config.format_assertion ?retriever schema_json;
        ref_siblings_apply = true;
        recursive_ref_enabled = false;
        recursive_ref_target = None;
        dynamic_ref_enabled = true;
      }
  | None -> config

let compile_draft07 ?(format_assertion = false) ?base_uri ?retriever schema_json
    =
  compile_with_profile ~schema_dialect:Registry.draft07_schema_dialect
    ~id_keyword:"$id" ~allow_boolean_schemas:true ~ref_siblings_apply:false
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(draft07_select_config ?retriever)
    Draft07_keywords.all_keywords ~format_assertion ?base_uri ?retriever
    schema_json

let compile_draft2019_09 ?(format_assertion = false) ?base_uri ?retriever
    schema_json =
  let keywords =
    Draft2019_09_keywords.keywords_for_schema ?retriever schema_json
  in
  compile_with_profile ~schema_dialect:Registry.draft2019_09_schema_dialect
    ~id_keyword:"$id" ~allow_boolean_schemas:true ~ref_siblings_apply:true
    ~recursive_ref_enabled:true ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(draft2019_09_select_config ?retriever)
    keywords ~format_assertion ?base_uri ?retriever schema_json

let compile_draft2020_12 ?(format_assertion = false) ?base_uri ?retriever
    schema_json =
  let keywords =
    Draft2020_12_keywords.keywords_for_schema ~format_assertion ?retriever
      schema_json
  in
  compile_with_profile ~schema_dialect:Registry.draft2020_12_schema_dialect
    ~id_keyword:"$id" ~allow_boolean_schemas:true ~ref_siblings_apply:true
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:true ~dynamic_ref_targets:[]
    ~select_config:(draft2020_12_select_config ?retriever)
    keywords ~format_assertion ?base_uri ?retriever schema_json

let metaschema_retriever ?retriever uri =
  match Metaschema_bundle.find uri with
  | Some metaschema -> Some metaschema
  | None -> ( match retriever with Some f -> f uri | None -> None)

let compile_metaschema ?retriever meta_uri meta_json =
  let retriever = metaschema_retriever ?retriever in
  let compile_by_uri uri =
    match strip_trailing_hash uri with
    | "http://json-schema.org/draft-03/schema"
    | "https://json-schema.org/draft-03/schema" ->
        compile_draft03 Draft03_keywords.all_keywords ~retriever meta_json
    | "http://json-schema.org/draft-04/schema"
    | "https://json-schema.org/draft-04/schema" ->
        compile_draft04 Draft04_keywords.all_keywords ~retriever meta_json
    | "http://json-schema.org/draft-06/schema"
    | "https://json-schema.org/draft-06/schema" ->
        compile_draft06 Draft06_keywords.all_keywords ~retriever meta_json
    | "http://json-schema.org/draft-07/schema"
    | "https://json-schema.org/draft-07/schema" ->
        compile_draft07 ~retriever meta_json
    | "http://json-schema.org/draft/2019-09/schema"
    | "https://json-schema.org/draft/2019-09/schema" ->
        compile_draft2019_09 ~retriever meta_json
    | "http://json-schema.org/draft/2020-12/schema"
    | "https://json-schema.org/draft/2020-12/schema" ->
        compile_draft2020_12 ~retriever meta_json
    | _ -> compile_draft2020_12 ~retriever meta_json
  in
  match schema_uri meta_json with
  | Some uri -> compile_by_uri uri
  | None -> compile_by_uri (Uri.to_string meta_uri)

let metaschema_uri_of_string s =
  try Ok (Uri.of_string s) with _ -> Error "metaschema URI cannot be parsed"

let resolve_metaschema ?retriever schema_uri =
  match metaschema_uri_of_string schema_uri with
  | Error _ as error -> error
  | Ok uri -> (
      let retriever = metaschema_retriever ?retriever in
      let fetch_uri = Uri_util.without_fragment uri in
      match retriever fetch_uri with
      | Some metaschema -> Ok (fetch_uri, metaschema)
      | None -> Error "metaschema URI could not be resolved")

let run_validate v instance = v instance Json_pointer.empty
let run_is_valid v instance = run_validate v instance = []

let schema_document_error path keyword message =
  Error.make ~instance_path:path ~schema_path:path ~keyword message

let supported_vocabulary_uris =
  [
    "https://json-schema.org/draft/2019-09/vocab/core";
    "https://json-schema.org/draft/2019-09/vocab/applicator";
    "https://json-schema.org/draft/2019-09/vocab/validation";
    "https://json-schema.org/draft/2019-09/vocab/meta-data";
    "https://json-schema.org/draft/2019-09/vocab/format";
    "https://json-schema.org/draft/2019-09/vocab/content";
    "https://json-schema.org/draft/2020-12/vocab/core";
    "https://json-schema.org/draft/2020-12/vocab/applicator";
    "https://json-schema.org/draft/2020-12/vocab/unevaluated";
    "https://json-schema.org/draft/2020-12/vocab/validation";
    "https://json-schema.org/draft/2020-12/vocab/meta-data";
    "https://json-schema.org/draft/2020-12/vocab/format-annotation";
    "https://json-schema.org/draft/2020-12/vocab/format-assertion";
    "https://json-schema.org/draft/2020-12/vocab/content";
  ]

let supported_vocabulary_uri uri =
  List.mem (strip_trailing_hash uri) supported_vocabulary_uris

let required_unsupported_vocabulary_uris = function
  | `Assoc pairs -> (
      match List.assoc_opt "$vocabulary" pairs with
      | Some (`Assoc vocabularies) ->
          vocabularies
          |> List.filter_map (fun (uri, required) ->
              match required with
              | `Bool true when not (supported_vocabulary_uri uri) -> Some uri
              | _ -> None)
      | _ -> [])
  | _ -> []

let rec rebase_schema_error base_path (error : Error.t) =
  {
    error with
    instance_path = base_path @ error.instance_path;
    context = List.map (rebase_schema_error base_path) error.context;
  }

let rec path_has_prefix prefix path =
  match (prefix, path) with
  | [], _ -> true
  | p :: ps, x :: xs when p = x -> path_has_prefix ps xs
  | _ -> false

let rec drop_path_prefix prefix path =
  match (prefix, path) with
  | [], rest -> Some rest
  | p :: ps, x :: xs when p = x -> drop_path_prefix ps xs
  | _ -> None

let replace_list_at index f values =
  List.mapi (fun i value -> if i = index then f value else value) values

let rec replace_json_at path replacement json =
  match (path, json) with
  | [], _ -> replacement
  | token :: rest, `Assoc pairs ->
      `Assoc
        (List.map
           (fun (key, value) ->
             if key = token then (key, replace_json_at rest replacement value)
             else (key, value))
           pairs)
  | token :: rest, `List values -> (
      match int_of_string_opt token with
      | Some index when index >= 0 && index < List.length values ->
          `List
            (replace_list_at index (replace_json_at rest replacement) values)
      | _ -> json)
  | _ -> json

let schema_with_masked_embedded_resources
    (all_resources : Registry.schema_resource list)
    (resource : Registry.schema_resource) =
  all_resources
  |> List.filter_map (fun (candidate : Registry.schema_resource) ->
      if
        candidate.path <> resource.path
        && path_has_prefix resource.path candidate.path
      then drop_path_prefix resource.path candidate.path
      else None)
  |> List.fold_left
       (fun schema path -> replace_json_at path (`Bool true) schema)
       resource.schema

let validate_resource_against_metaschema ?retriever all_resources
    (resource : Registry.schema_resource) =
  match resolve_metaschema ?retriever resource.schema_uri with
  | Error message ->
      [
        schema_document_error
          (Json_pointer.append resource.path "$schema")
          "$schema" message;
      ]
  | Ok (meta_uri, metaschema) -> (
      match required_unsupported_vocabulary_uris metaschema with
      | unsupported_uri :: _ ->
          [
            schema_document_error
              (Json_pointer.append resource.path "$schema")
              "$vocabulary"
              (Printf.sprintf "required vocabulary is not supported: %s"
                 unsupported_uri);
          ]
      | [] ->
          let schema =
            schema_with_masked_embedded_resources all_resources resource
          in
          let validator = compile_metaschema ?retriever meta_uri metaschema in
          validator schema Json_pointer.empty
          |> List.map (rebase_schema_error resource.path))

let root_declares_schema_uri = function
  | `Assoc pairs -> (
      match List.assoc_opt "$schema" pairs with
      | Some (`String _) -> true
      | _ -> false)
  | _ -> false

let validate_schema_with_profile ~schema_dialect ~default_schema_uri ?base_uri:_
    ?retriever schema_json =
  let local_errors =
    Registry.validate_schema_keywords ~schema_dialect
      ~schema_dialect_selector:Registry.standard_schema_dialect_selector
      schema_json
  in
  if local_errors <> [] then local_errors
  else
    let declared_resources =
      Registry.schema_resources_with_schema_uri ~schema_dialect
        ~schema_dialect_selector:Registry.standard_schema_dialect_selector
        schema_json
    in
    let resources =
      if root_declares_schema_uri schema_json then declared_resources
      else
        {
          Registry.path = Json_pointer.empty;
          schema_uri = default_schema_uri;
          schema = schema_json;
        }
        :: declared_resources
    in
    resources
    |> List.concat_map
         (validate_resource_against_metaschema ?retriever resources)

let is_valid_schema_with_profile ~schema_dialect ~default_schema_uri ?base_uri
    ?retriever schema_json =
  validate_schema_with_profile ~schema_dialect ~default_schema_uri ?base_uri
    ?retriever schema_json
  = []

let effective_root_base ~id_keyword base_uri schema_json =
  match schema_json with
  | `Assoc pairs -> (
      match List.assoc_opt id_keyword pairs with
      | Some (`String id_str) ->
          let id_uri = Uri.of_string id_str in
          let resolved = Uri_util.resolve ~base:base_uri id_uri in
          if Uri_util.fragment id_uri <> None && Uri.path id_uri = "" then
            base_uri
          else Uri_util.without_fragment resolved
      | _ -> base_uri)
  | _ -> base_uri

let absolute_keyword_location base_uri keyword_location =
  if Uri.to_string base_uri = "" then None
  else
    Some
      (Uri.with_fragment base_uri
         (Some (Json_pointer.to_string keyword_location)))

let metadata_keywords =
  [
    "title";
    "description";
    "default";
    "deprecated";
    "readOnly";
    "writeOnly";
    "examples";
  ]

let content_annotation_keywords =
  [ "contentEncoding"; "contentMediaType"; "contentSchema" ]

let keyword_names (keywords : Compiler.keyword_compiler list) =
  List.map
    (fun (keyword : Compiler.keyword_compiler) -> keyword.keyword)
    keywords

let standard_keyword_names =
  List.sort_uniq String.compare
    ([
       "$anchor";
       "$comment";
       "$defs";
       "$dynamicAnchor";
       "$dynamicRef";
       "$id";
       "$recursiveAnchor";
       "$recursiveRef";
       "$ref";
       "$schema";
       "$vocabulary";
       "definitions";
       "id";
       "format";
     ]
    @ metadata_keywords @ content_annotation_keywords
    @ keyword_names Draft03_keywords.all_keywords
    @ keyword_names Draft04_keywords.all_keywords
    @ keyword_names Draft06_keywords.all_keywords
    @ keyword_names Draft07_keywords.all_keywords
    @ keyword_names Draft2019_09_keywords.all_keywords
    @ keyword_names Draft2020_12_keywords.all_keywords)

let annotation_at base_uri schema_path instance_path keyword value =
  let keyword_location = Json_pointer.append schema_path keyword in
  {
    keyword;
    value;
    instance_location = instance_path;
    schema_location = schema_path;
    keyword_location;
    absolute_keyword_location =
      absolute_keyword_location base_uri keyword_location;
  }

let metadata_annotations_at base_uri schema_path instance_path pairs =
  List.filter_map
    (fun keyword ->
      match List.assoc_opt keyword pairs with
      | Some value ->
          Some (annotation_at base_uri schema_path instance_path keyword value)
      | None -> None)
    metadata_keywords

let unknown_annotations_at base_uri schema_path instance_path pairs =
  List.filter_map
    (fun (keyword, value) ->
      if List.mem keyword standard_keyword_names then None
      else Some (annotation_at base_uri schema_path instance_path keyword value))
    pairs

let format_annotations_at base_uri schema_path instance_path pairs instance =
  match (instance, List.assoc_opt "format" pairs) with
  | `String _, Some (`String _ as value) ->
      [ annotation_at base_uri schema_path instance_path "format" value ]
  | _ -> []

let content_annotations_at evaluator base_uri schema_path instance_path pairs
    instance =
  if evaluator.draft_rank < 7 then []
  else
    match instance with
    | `String _ ->
        let string_keyword keyword =
          match List.assoc_opt keyword pairs with
          | Some (`String _ as value) ->
              [ annotation_at base_uri schema_path instance_path keyword value ]
          | _ -> []
        in
        let content_schema =
          if evaluator.draft_rank >= 2019 then
            match
              ( List.assoc_opt "contentMediaType" pairs,
                List.assoc_opt "contentSchema" pairs )
            with
            | Some (`String _), Some value ->
                [
                  annotation_at base_uri schema_path instance_path
                    "contentSchema" value;
                ]
            | _ -> []
          else []
        in
        string_keyword "contentMediaType"
        @ string_keyword "contentEncoding"
        @ content_schema
    | _ -> []

let schema_valid_at evaluator base_uri schema instance path =
  let v = evaluator.compile_schema ~base_uri schema in
  v instance path = []

let list_indexed values = List.mapi (fun index value -> (index, value)) values
let add_path path token = Json_pointer.append path token

let schema_local_base evaluator base_uri pairs =
  match List.assoc_opt evaluator.id_keyword pairs with
  | Some (`String id_str) ->
      let id_uri = Uri.of_string id_str in
      let resolved = Uri_util.resolve ~base:base_uri id_uri in
      if Uri_util.fragment id_uri <> None && Uri.path id_uri = "" then base_uri
      else Uri_util.without_fragment resolved
  | _ -> base_uri

let add_dynamic_resource_targets registry resource_uri targets =
  Registry.dynamic_anchors_for_resource registry resource_uri
  |> List.fold_left
       (fun acc (name, uri) ->
         if List.mem_assoc name acc then acc else acc @ [ (name, uri) ])
       targets

let recursive_ref_target_at evaluator local_base_uri pairs recursive_ref_target
    =
  match List.assoc_opt "$recursiveAnchor" pairs with
  | Some (`Bool true) -> (
      match recursive_ref_target with
      | Some _ as target -> target
      | None -> Some local_base_uri)
  | _ when List.mem_assoc evaluator.id_keyword pairs -> None
  | _ -> recursive_ref_target

let dynamic_ref_plain_name ref_str =
  let uri = Uri.of_string ref_str in
  match Uri_util.fragment uri with
  | Some name when name <> "" && name.[0] <> '/' -> Some name
  | _ -> None

let resolve_ref_uri evaluator base_uri local_base_uri dynamic_ref_targets
    recursive_ref_target keyword ref_str =
  match (keyword, ref_str, recursive_ref_target) with
  | "$recursiveRef", "#", Some target -> Uri.with_fragment target (Some "")
  | "$dynamicRef", _, _ when evaluator.config.dynamic_ref_enabled -> (
      let ref_uri = Uri.of_string ref_str in
      let resolved = Uri_util.resolve ~base:local_base_uri ref_uri in
      match dynamic_ref_plain_name ref_str with
      | Some name
        when Registry.is_dynamic_anchor_uri evaluator.registry resolved -> (
          match List.assoc_opt name dynamic_ref_targets with
          | Some target -> target
          | None -> resolved)
      | _ -> resolved)
  | "$ref", _, _ when not evaluator.config.ref_siblings_apply ->
      Uri_util.resolve ~base:base_uri (Uri.of_string ref_str)
  | _ -> Uri_util.resolve ~base:local_base_uri (Uri.of_string ref_str)

type evaluation_facts = {
  annotations : annotation list;
  evaluated_properties : string list;
  evaluated_items : int list;
}

let empty_facts =
  { annotations = []; evaluated_properties = []; evaluated_items = [] }

let add_unique value values =
  if List.mem value values then values else value :: values

let merge_facts left right =
  {
    annotations = left.annotations @ right.annotations;
    evaluated_properties =
      List.fold_left
        (fun acc value -> add_unique value acc)
        left.evaluated_properties right.evaluated_properties;
    evaluated_items =
      List.fold_left
        (fun acc value -> add_unique value acc)
        left.evaluated_items right.evaluated_items;
  }

let merge_many facts = List.fold_left merge_facts empty_facts facts

let merge_annotations left right =
  { left with annotations = left.annotations @ right.annotations }

let add_evaluated_property name facts =
  {
    facts with
    evaluated_properties = add_unique name facts.evaluated_properties;
  }

let add_evaluated_item index facts =
  { facts with evaluated_items = add_unique index facts.evaluated_items }

let facts_of_annotations annotations = { empty_facts with annotations }

let rec collect_facts ?(depth = 32) ?(dynamic_ref_targets = [])
    ?recursive_ref_target evaluator base_uri schema_path instance_path schema
    instance =
  if depth <= 0 then empty_facts
  else if not (schema_valid_at evaluator base_uri schema instance instance_path)
  then empty_facts
  else
    match schema with
    | `Assoc pairs ->
        let local_base_uri = schema_local_base evaluator base_uri pairs in
        let recursive_ref_target =
          recursive_ref_target_at evaluator local_base_uri pairs
            recursive_ref_target
        in
        let dynamic_ref_targets =
          if evaluator.config.dynamic_ref_enabled then
            add_dynamic_resource_targets evaluator.registry local_base_uri
              dynamic_ref_targets
          else dynamic_ref_targets
        in
        let ref_facts =
          collect_reference_facts ~depth ~dynamic_ref_targets
            ?recursive_ref_target evaluator base_uri local_base_uri schema_path
            instance_path pairs instance
        in
        if
          List.mem_assoc "$ref" pairs && not evaluator.config.ref_siblings_apply
        then ref_facts
        else
          merge_facts
            (merge_facts
               (facts_of_annotations
                  (metadata_annotations_at local_base_uri schema_path
                     instance_path pairs
                  @ format_annotations_at local_base_uri schema_path
                      instance_path pairs instance
                  @ content_annotations_at evaluator local_base_uri schema_path
                      instance_path pairs instance
                  @ unknown_annotations_at local_base_uri schema_path
                      instance_path pairs))
               ref_facts)
            (collect_applicator_facts ~depth ~dynamic_ref_targets
               ?recursive_ref_target evaluator local_base_uri schema_path
               instance_path pairs instance)
    | _ -> empty_facts

and collect_child_facts ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path schema instance =
  collect_facts ~depth:(depth - 1) ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path schema instance

and collect_reference_facts ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri local_base_uri _schema_path instance_path pairs instance
    =
  let collect keyword enabled acc =
    if not enabled then acc
    else
      match List.assoc_opt keyword pairs with
      | Some (`String ref_str) -> (
          let resolved =
            resolve_ref_uri evaluator base_uri local_base_uri
              dynamic_ref_targets recursive_ref_target keyword ref_str
          in
          match
            Registry.resolve_with_base_and_path evaluator.registry resolved
          with
          | Some (target_schema, target_base, target_path)
            when schema_valid_at evaluator target_base target_schema instance
                   instance_path ->
              merge_facts acc
                (collect_child_facts ~depth ~dynamic_ref_targets
                   ?recursive_ref_target evaluator target_base target_path
                   instance_path target_schema instance)
          | _ -> acc)
      | _ -> acc
  in
  empty_facts |> collect "$ref" true
  |> collect "$recursiveRef" evaluator.config.recursive_ref_enabled
  |> collect "$dynamicRef" evaluator.config.dynamic_ref_enabled

and collect_applicator_facts ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path pairs instance =
  let collect_schema_array keyword =
    match List.assoc_opt keyword pairs with
    | Some (`List schemas) ->
        schemas |> list_indexed
        |> List.fold_left
             (fun acc (index, schema) ->
               merge_facts acc
                 (collect_child_facts ~depth ~dynamic_ref_targets
                    ?recursive_ref_target evaluator base_uri
                    (add_path
                       (add_path schema_path keyword)
                       (string_of_int index))
                    instance_path schema instance))
             empty_facts
    | _ -> empty_facts
  in
  let prior =
    merge_many
      [
        collect_object_applicator_facts ~depth ~dynamic_ref_targets
          ?recursive_ref_target evaluator base_uri schema_path instance_path
          pairs instance;
        collect_array_applicator_facts ~depth ~dynamic_ref_targets
          ?recursive_ref_target evaluator base_uri schema_path instance_path
          pairs instance;
        collect_schema_array "allOf";
        collect_schema_array "anyOf";
        collect_schema_array "oneOf";
        collect_dependent_schema_facts ~depth ~dynamic_ref_targets
          ?recursive_ref_target evaluator base_uri schema_path instance_path
          pairs instance;
        collect_conditional_facts ~depth ~dynamic_ref_targets
          ?recursive_ref_target evaluator base_uri schema_path instance_path
          pairs instance;
      ]
  in
  merge_facts prior
    (collect_unevaluated_facts ~depth ~dynamic_ref_targets ?recursive_ref_target
       evaluator base_uri schema_path instance_path pairs instance prior)

and collect_object_applicator_facts ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path pairs
    instance =
  match instance with
  | `Assoc instance_pairs ->
      let properties =
        match List.assoc_opt "properties" pairs with
        | Some (`Assoc props) -> props
        | _ -> []
      in
      let property_annotations =
        properties
        |> List.fold_left
             (fun acc (name, schema) ->
               match List.assoc_opt name instance_pairs with
               | Some value ->
                   let child_path = add_path instance_path name in
                   if schema_valid_at evaluator base_uri schema value child_path
                   then
                     add_evaluated_property name
                       (merge_annotations acc
                          (collect_child_facts ~depth ~dynamic_ref_targets
                             ?recursive_ref_target evaluator base_uri
                             (add_path (add_path schema_path "properties") name)
                             child_path schema value))
                   else acc
               | None -> acc)
             empty_facts
      in
      let pattern_properties =
        match List.assoc_opt "patternProperties" pairs with
        | Some (`Assoc patterns) ->
            patterns
            |> List.filter_map (fun (pattern, schema) ->
                match Regex.compile pattern with
                | Ok re -> Some (pattern, re, schema)
                | Error _ -> None)
        | _ -> []
      in
      let pattern_annotations =
        instance_pairs
        |> List.fold_left
             (fun acc (name, value) ->
               pattern_properties
               |> List.fold_left
                    (fun acc (pattern, re, schema) ->
                      if Regex.matches re name then
                        let child_path = add_path instance_path name in
                        if
                          schema_valid_at evaluator base_uri schema value
                            child_path
                        then
                          add_evaluated_property name
                            (merge_annotations acc
                               (collect_child_facts ~depth ~dynamic_ref_targets
                                  ?recursive_ref_target evaluator base_uri
                                  (add_path
                                     (add_path schema_path "patternProperties")
                                     pattern)
                                  child_path schema value))
                        else acc
                      else acc)
                    acc)
             empty_facts
      in
      let known_property name =
        List.mem_assoc name properties
        || List.exists
             (fun (_, re, _) -> Regex.matches re name)
             pattern_properties
      in
      let additional_annotations =
        match List.assoc_opt "additionalProperties" pairs with
        | Some ((`Assoc _ | `Bool _) as schema) ->
            instance_pairs
            |> List.fold_left
                 (fun acc (name, value) ->
                   if known_property name then acc
                   else
                     let child_path = add_path instance_path name in
                     if
                       schema_valid_at evaluator base_uri schema value
                         child_path
                     then
                       add_evaluated_property name
                         (merge_annotations acc
                            (collect_child_facts ~depth ~dynamic_ref_targets
                               ?recursive_ref_target evaluator base_uri
                               (add_path schema_path "additionalProperties")
                               child_path schema value))
                     else acc)
                 empty_facts
        | _ -> empty_facts
      in
      merge_many
        [ property_annotations; pattern_annotations; additional_annotations ]
  | _ -> empty_facts

and collect_array_applicator_facts ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path pairs
    instance =
  match instance with
  | `List items ->
      let prefix_len, prefix_annotations =
        match List.assoc_opt "prefixItems" pairs with
        | Some (`List schemas) when evaluator.draft_rank >= 2020 ->
            let annotations =
              items |> list_indexed
              |> List.fold_left
                   (fun acc (index, item) ->
                     if index < List.length schemas then
                       let schema = List.nth schemas index in
                       let item_path =
                         add_path instance_path (string_of_int index)
                       in
                       if
                         schema_valid_at evaluator base_uri schema item
                           item_path
                       then
                         add_evaluated_item index
                           (merge_annotations acc
                              (collect_child_facts ~depth ~dynamic_ref_targets
                                 ?recursive_ref_target evaluator base_uri
                                 (add_path
                                    (add_path schema_path "prefixItems")
                                    (string_of_int index))
                                 item_path schema item))
                       else acc
                     else acc)
                   empty_facts
            in
            (List.length schemas, annotations)
        | _ -> (0, empty_facts)
      in
      let item_annotations =
        match List.assoc_opt "items" pairs with
        | Some (`List schemas) when evaluator.draft_rank < 2020 ->
            items |> list_indexed
            |> List.fold_left
                 (fun acc (index, item) ->
                   if index < List.length schemas then
                     let schema = List.nth schemas index in
                     let item_path =
                       add_path instance_path (string_of_int index)
                     in
                     if schema_valid_at evaluator base_uri schema item item_path
                     then
                       add_evaluated_item index
                         (merge_annotations acc
                            (collect_child_facts ~depth ~dynamic_ref_targets
                               ?recursive_ref_target evaluator base_uri
                               (add_path
                                  (add_path schema_path "items")
                                  (string_of_int index))
                               item_path schema item))
                     else acc
                   else acc)
                 empty_facts
        | Some ((`Assoc _ | `Bool _) as schema) ->
            items |> list_indexed
            |> List.fold_left
                 (fun acc (index, item) ->
                   if evaluator.draft_rank >= 2020 && index < prefix_len then
                     acc
                   else
                     let item_path =
                       add_path instance_path (string_of_int index)
                     in
                     if schema_valid_at evaluator base_uri schema item item_path
                     then
                       add_evaluated_item index
                         (merge_annotations acc
                            (collect_child_facts ~depth ~dynamic_ref_targets
                               ?recursive_ref_target evaluator base_uri
                               (add_path schema_path "items")
                               item_path schema item))
                     else acc)
                 empty_facts
        | _ -> empty_facts
      in
      let contains_annotations =
        match List.assoc_opt "contains" pairs with
        | Some schema ->
            items |> list_indexed
            |> List.fold_left
                 (fun acc (index, item) ->
                   let item_path =
                     add_path instance_path (string_of_int index)
                   in
                   if schema_valid_at evaluator base_uri schema item item_path
                   then
                     add_evaluated_item index
                       (merge_annotations acc
                          (collect_child_facts ~depth ~dynamic_ref_targets
                             ?recursive_ref_target evaluator base_uri
                             (add_path schema_path "contains")
                             item_path schema item))
                   else acc)
                 empty_facts
        | None -> empty_facts
      in
      merge_many [ prefix_annotations; item_annotations; contains_annotations ]
  | _ -> empty_facts

and collect_dependent_schema_facts ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path pairs
    instance =
  match (instance, List.assoc_opt "dependentSchemas" pairs) with
  | `Assoc instance_pairs, Some (`Assoc schemas) ->
      schemas
      |> List.fold_left
           (fun acc (name, schema) ->
             if List.mem_assoc name instance_pairs then
               merge_facts acc
                 (collect_child_facts ~depth ~dynamic_ref_targets
                    ?recursive_ref_target evaluator base_uri
                    (add_path (add_path schema_path "dependentSchemas") name)
                    instance_path schema instance)
             else acc)
           empty_facts
  | _ -> empty_facts

and collect_conditional_facts ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path pairs instance =
  match List.assoc_opt "if" pairs with
  | Some if_schema -> (
      if schema_valid_at evaluator base_uri if_schema instance instance_path
      then
        let if_facts =
          collect_child_facts ~depth ~dynamic_ref_targets ?recursive_ref_target
            evaluator base_uri
            (add_path schema_path "if")
            instance_path if_schema instance
        in
        merge_facts if_facts
          (match List.assoc_opt "then" pairs with
          | Some then_schema ->
              collect_child_facts ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri
                (add_path schema_path "then")
                instance_path then_schema instance
          | None -> empty_facts)
      else
        match List.assoc_opt "else" pairs with
        | Some else_schema ->
            collect_child_facts ~depth ~dynamic_ref_targets
              ?recursive_ref_target evaluator base_uri
              (add_path schema_path "else")
              instance_path else_schema instance
        | None -> empty_facts)
  | None -> empty_facts

and collect_unevaluated_facts ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path pairs instance prior =
  if evaluator.draft_rank < 2019 then empty_facts
  else
    let property_facts =
      match (instance, List.assoc_opt "unevaluatedProperties" pairs) with
      | `Assoc instance_pairs, Some (`Bool true) ->
          List.fold_left
            (fun acc (name, _) ->
              if List.mem name prior.evaluated_properties then acc
              else add_evaluated_property name acc)
            empty_facts instance_pairs
      | `Assoc instance_pairs, Some ((`Assoc _ | `Bool _) as schema) ->
          instance_pairs
          |> List.fold_left
               (fun acc (name, value) ->
                 if List.mem name prior.evaluated_properties then acc
                 else
                   let child_path = add_path instance_path name in
                   if schema_valid_at evaluator base_uri schema value child_path
                   then
                     add_evaluated_property name
                       (merge_annotations acc
                          (collect_child_facts ~depth ~dynamic_ref_targets
                             ?recursive_ref_target evaluator base_uri
                             (add_path schema_path "unevaluatedProperties")
                             child_path schema value))
                   else acc)
               empty_facts
      | _ -> empty_facts
    in
    let item_facts =
      match (instance, List.assoc_opt "unevaluatedItems" pairs) with
      | `List items, Some (`Bool true) ->
          items |> list_indexed
          |> List.fold_left
               (fun acc (index, _) ->
                 if List.mem index prior.evaluated_items then acc
                 else add_evaluated_item index acc)
               empty_facts
      | `List items, Some ((`Assoc _ | `Bool _) as schema) ->
          items |> list_indexed
          |> List.fold_left
               (fun acc (index, item) ->
                 if List.mem index prior.evaluated_items then acc
                 else
                   let item_path =
                     add_path instance_path (string_of_int index)
                   in
                   if schema_valid_at evaluator base_uri schema item item_path
                   then
                     add_evaluated_item index
                       (merge_annotations acc
                          (collect_child_facts ~depth ~dynamic_ref_targets
                             ?recursive_ref_target evaluator base_uri
                             (add_path schema_path "unevaluatedItems")
                             item_path schema item))
                   else acc)
               empty_facts
      | _ -> empty_facts
    in
    merge_facts property_facts item_facts

let collect_annotations evaluator base_uri schema_path instance_path schema
    instance =
  (collect_facts evaluator base_uri schema_path instance_path schema instance)
    .annotations

let output_unit ?error ?annotation ?(errors = []) ?(annotations = []) ~valid
    ~keyword_location ?absolute_keyword_location ~instance_location () =
  {
    valid;
    keyword_location;
    absolute_keyword_location;
    instance_location;
    error;
    annotation;
    errors;
    annotations;
  }

let output_unit_of_annotation (annotation : annotation) =
  output_unit ~valid:true ~keyword_location:annotation.keyword_location
    ?absolute_keyword_location:annotation.absolute_keyword_location
    ~instance_location:annotation.instance_location ~annotation:annotation.value
    ()

let error_absolute_keyword_location base_uri (error : error) =
  absolute_keyword_location base_uri error.schema_path

let output_unit_of_error_leaf base_uri (error : error) =
  output_unit ~valid:false ~keyword_location:error.schema_path
    ?absolute_keyword_location:(error_absolute_keyword_location base_uri error)
    ~instance_location:error.instance_path ~error:error.message ()

let rec detailed_output_unit_of_error base_uri (error : error) =
  output_unit ~valid:false ~keyword_location:error.schema_path
    ?absolute_keyword_location:(error_absolute_keyword_location base_uri error)
    ~instance_location:error.instance_path ~error:error.message
    ~errors:(List.map (detailed_output_unit_of_error base_uri) error.context)
    ()

let rec basic_output_units_of_error base_uri error =
  output_unit_of_error_leaf base_uri error
  :: List.concat_map (basic_output_units_of_error base_uri) error.context

let rec json_of_output_unit (unit : output_unit) =
  let required =
    [
      ("valid", `Bool unit.valid);
      ("keywordLocation", `String (Json_pointer.to_string unit.keyword_location));
      ( "instanceLocation",
        `String (Json_pointer.to_string unit.instance_location) );
    ]
  in
  let optional =
    (match unit.absolute_keyword_location with
      | None -> []
      | Some uri -> [ ("absoluteKeywordLocation", `String (Uri.to_string uri)) ])
    @ (match unit.error with
      | None -> []
      | Some message -> [ ("error", `String message) ])
    @ (match unit.annotation with
      | None -> []
      | Some value -> [ ("annotation", value) ])
    @ (match unit.errors with
      | [] -> []
      | errors -> [ ("errors", `List (List.map json_of_output_unit errors)) ])
    @
    match unit.annotations with
    | [] -> []
    | annotations ->
        [ ("annotations", `List (List.map json_of_output_unit annotations)) ]
  in
  `Assoc (required @ optional)

let rec path_has_prefix prefix path =
  match (prefix, path) with
  | [], _ -> true
  | _ :: _, [] -> false
  | p :: ps, x :: xs -> p = x && path_has_prefix ps xs

let rec flatten_errors (errors : error list) =
  errors
  @ List.concat_map
      (fun (error : Error.t) -> flatten_errors error.context)
      errors

let json_of_root_output_unit root_unit = json_of_output_unit root_unit

let errors_under schema_path (all_errors : error list) =
  List.filter
    (fun (error : Error.t) -> path_has_prefix schema_path error.schema_path)
    all_errors

let errors_at schema_path (all_errors : error list) =
  List.filter
    (fun (error : Error.t) -> error.schema_path = schema_path)
    all_errors

let verbose_keyword_unit base_uri schema_path instance_path ?(children = [])
    (all_errors : error list) =
  let valid =
    errors_under schema_path all_errors = []
    && List.for_all (fun (child : output_unit) -> child.valid) children
  in
  let absolute_keyword_location =
    absolute_keyword_location base_uri schema_path
  in
  if valid then
    output_unit ~valid:true ~keyword_location:schema_path
      ?absolute_keyword_location ~instance_location:instance_path
      ~errors:children ()
  else
    match children with
    | _ :: _ ->
        output_unit ~valid:false ~keyword_location:schema_path
          ?absolute_keyword_location ~instance_location:instance_path
          ~errors:children ()
    | [] -> (
        match errors_at schema_path all_errors with
        | error :: _ ->
            output_unit ~valid:false ~keyword_location:schema_path
              ?absolute_keyword_location ~instance_location:error.instance_path
              ~error:error.message
              ~errors:
                (List.map
                   (detailed_output_unit_of_error base_uri)
                   error.context)
              ()
        | [] ->
            output_unit ~valid:false ~keyword_location:schema_path
              ?absolute_keyword_location ~instance_location:instance_path
              ~error:"validation failed" ())

let verbose_additional_properties_unit base_uri schema_path instance_path pairs
    instance (all_errors : error list) =
  match instance with
  | `Assoc instance_pairs ->
      let keyword_path = add_path schema_path "additionalProperties" in
      let property_names =
        match List.assoc_opt "properties" pairs with
        | Some (`Assoc props) -> List.map fst props
        | _ -> []
      in
      let patterns =
        match List.assoc_opt "patternProperties" pairs with
        | Some (`Assoc pattern_schemas) ->
            List.filter_map
              (fun (pattern, _) ->
                match Regex.compile pattern with
                | Ok re -> Some re
                | Error _ -> None)
              pattern_schemas
        | _ -> []
      in
      let is_additional name =
        not
          (List.mem name property_names
          || List.exists (fun re -> Regex.matches re name) patterns)
      in
      let additional_names =
        instance_pairs |> List.map fst |> List.filter is_additional
      in
      let leaf_errors =
        all_errors
        |> List.filter (fun (error : Error.t) ->
            error.schema_path = keyword_path
            && List.exists
                 (fun name -> error.instance_path = add_path instance_path name)
                 additional_names)
      in
      verbose_keyword_unit base_uri keyword_path instance_path
        ~children:
          (List.map (detailed_output_unit_of_error base_uri) leaf_errors)
        all_errors
  | _ ->
      verbose_keyword_unit base_uri
        (add_path schema_path "additionalProperties")
        instance_path all_errors

let verbose_direct_keyword_names =
  [
    "type";
    "enum";
    "const";
    "multipleOf";
    "maximum";
    "exclusiveMaximum";
    "minimum";
    "exclusiveMinimum";
    "maxLength";
    "minLength";
    "pattern";
    "maxItems";
    "minItems";
    "uniqueItems";
    "maxContains";
    "minContains";
    "maxProperties";
    "minProperties";
    "required";
    "dependentRequired";
    "format";
  ]

let rec verbose_output_units ?(depth = 32) ?(dynamic_ref_targets = [])
    ?recursive_ref_target evaluator base_uri schema_path instance_path schema
    instance all_errors =
  if depth <= 0 then []
  else
    match schema with
    | `Bool true -> []
    | `Bool false ->
        [ verbose_keyword_unit base_uri schema_path instance_path all_errors ]
    | `Assoc pairs ->
        let local_base_uri = schema_local_base evaluator base_uri pairs in
        let recursive_ref_target =
          recursive_ref_target_at evaluator local_base_uri pairs
            recursive_ref_target
        in
        let dynamic_ref_targets =
          if evaluator.config.dynamic_ref_enabled then
            add_dynamic_resource_targets evaluator.registry local_base_uri
              dynamic_ref_targets
          else dynamic_ref_targets
        in
        if
          List.mem_assoc "$ref" pairs && not evaluator.config.ref_siblings_apply
        then
          verbose_reference_units ~depth ~dynamic_ref_targets
            ?recursive_ref_target evaluator base_uri local_base_uri schema_path
            instance_path pairs instance all_errors
        else
          List.concat_map
            (verbose_keyword_units_for_pair ~depth ~dynamic_ref_targets
               ?recursive_ref_target evaluator local_base_uri schema_path
               instance_path pairs instance all_errors)
            pairs
    | _ -> []

and verbose_child_units ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path schema instance all_errors =
  verbose_output_units ~depth:(depth - 1) ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path schema
    instance all_errors

and verbose_keyword_units_for_pair ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path pairs
    instance all_errors (keyword, value) =
  let keyword_path = add_path schema_path keyword in
  if List.mem keyword verbose_direct_keyword_names then
    [ verbose_keyword_unit base_uri keyword_path instance_path all_errors ]
  else
    match (keyword, value) with
    | "$ref", `String _ | "$recursiveRef", `String _ | "$dynamicRef", `String _
      ->
        verbose_reference_units ~depth ~dynamic_ref_targets
          ?recursive_ref_target evaluator base_uri base_uri schema_path
          instance_path
          [ (keyword, value) ]
          instance all_errors
    | "properties", `Assoc prop_schemas ->
        let children =
          match instance with
          | `Assoc instance_pairs ->
              prop_schemas
              |> List.concat_map (fun (name, prop_schema) ->
                  match List.assoc_opt name instance_pairs with
                  | Some prop_value ->
                      verbose_child_units ~depth ~dynamic_ref_targets
                        ?recursive_ref_target evaluator base_uri
                        (add_path keyword_path name)
                        (add_path instance_path name)
                        prop_schema prop_value all_errors
                  | None -> [])
          | _ -> []
        in
        [
          verbose_keyword_unit base_uri keyword_path instance_path ~children
            all_errors;
        ]
    | "patternProperties", `Assoc pattern_schemas ->
        let compiled_patterns =
          pattern_schemas
          |> List.filter_map (fun (pattern, schema) ->
              match Regex.compile pattern with
              | Ok re -> Some (pattern, re, schema)
              | Error _ -> None)
        in
        let children =
          match instance with
          | `Assoc instance_pairs ->
              instance_pairs
              |> List.concat_map (fun (name, prop_value) ->
                  compiled_patterns
                  |> List.concat_map (fun (pattern, re, prop_schema) ->
                      if Regex.matches re name then
                        verbose_child_units ~depth ~dynamic_ref_targets
                          ?recursive_ref_target evaluator base_uri
                          (add_path keyword_path pattern)
                          (add_path instance_path name)
                          prop_schema prop_value all_errors
                      else []))
          | _ -> []
        in
        [
          verbose_keyword_unit base_uri keyword_path instance_path ~children
            all_errors;
        ]
    | "additionalProperties", _ ->
        [
          verbose_additional_properties_unit base_uri schema_path instance_path
            pairs instance all_errors;
        ]
    | "items", ((`Assoc _ | `Bool _ | `List _) as item_schema) ->
        [
          verbose_items_unit ~depth ~dynamic_ref_targets ?recursive_ref_target
            evaluator base_uri schema_path instance_path pairs item_schema
            instance all_errors;
        ]
    | "additionalItems", ((`Assoc _ | `Bool _) as schema) ->
        verbose_additional_items_unit ~depth ~dynamic_ref_targets
          ?recursive_ref_target evaluator base_uri schema_path instance_path
          pairs schema instance all_errors
    | "prefixItems", `List schemas ->
        [
          verbose_prefix_items_unit ~depth ~dynamic_ref_targets
            ?recursive_ref_target evaluator base_uri schema_path instance_path
            schemas instance all_errors;
        ]
    | "contains", ((`Assoc _ | `Bool _) as contains_schema) ->
        [
          verbose_contains_unit ~depth ~dynamic_ref_targets
            ?recursive_ref_target evaluator base_uri schema_path instance_path
            contains_schema instance all_errors;
        ]
    | "dependentSchemas", `Assoc schemas ->
        [
          verbose_dependent_schemas_unit ~depth ~dynamic_ref_targets
            ?recursive_ref_target evaluator base_uri schema_path instance_path
            schemas instance all_errors;
        ]
    | "dependencies", `Assoc dependencies ->
        verbose_dependencies_unit ~depth ~dynamic_ref_targets
          ?recursive_ref_target evaluator base_uri schema_path instance_path
          dependencies instance all_errors
    | "propertyNames", ((`Assoc _ | `Bool _) as property_name_schema) ->
        [
          verbose_property_names_unit ~depth ~dynamic_ref_targets
            ?recursive_ref_target evaluator base_uri schema_path instance_path
            property_name_schema instance all_errors;
        ]
    | "unevaluatedProperties", ((`Assoc _ | `Bool _) as schema) ->
        [
          verbose_unevaluated_properties_unit ~depth ~dynamic_ref_targets
            ?recursive_ref_target evaluator base_uri schema_path instance_path
            pairs schema instance all_errors;
        ]
    | "unevaluatedItems", ((`Assoc _ | `Bool _) as schema) ->
        [
          verbose_unevaluated_items_unit ~depth ~dynamic_ref_targets
            ?recursive_ref_target evaluator base_uri schema_path instance_path
            pairs schema instance all_errors;
        ]
    | ("allOf" | "anyOf" | "oneOf"), `List schemas ->
        let children =
          schemas |> list_indexed
          |> List.concat_map (fun (index, subschema) ->
              verbose_child_units ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri
                (add_path keyword_path (string_of_int index))
                instance_path subschema instance all_errors)
        in
        [
          verbose_keyword_unit base_uri keyword_path instance_path ~children
            all_errors;
        ]
    | "not", ((`Assoc _ | `Bool _) as subschema) ->
        let children =
          verbose_child_units ~depth ~dynamic_ref_targets ?recursive_ref_target
            evaluator base_uri keyword_path instance_path subschema instance
            all_errors
        in
        [
          verbose_keyword_unit base_uri keyword_path instance_path ~children
            all_errors;
        ]
    | "if", ((`Assoc _ | `Bool _) as if_schema) ->
        verbose_conditional_units ~depth ~dynamic_ref_targets
          ?recursive_ref_target evaluator base_uri schema_path instance_path
          pairs if_schema instance all_errors
    | "then", _ | "else", _ -> []
    | _ -> []

and verbose_items_unit ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path pairs item_schema instance
    all_errors =
  let keyword_path = add_path schema_path "items" in
  let children =
    match (instance, item_schema) with
    | `List items, `List schemas ->
        items |> list_indexed
        |> List.concat_map (fun (index, item) ->
            if index < List.length schemas then
              verbose_child_units ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri
                (add_path keyword_path (string_of_int index))
                (add_path instance_path (string_of_int index))
                (List.nth schemas index) item all_errors
            else [])
    | `List items, ((`Assoc _ | `Bool _) as schema) ->
        let start =
          if evaluator.draft_rank >= 2020 then
            match List.assoc_opt "prefixItems" pairs with
            | Some (`List schemas) -> List.length schemas
            | _ -> 0
          else 0
        in
        items |> list_indexed
        |> List.concat_map (fun (index, item) ->
            if index >= start then
              verbose_child_units ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri keyword_path
                (add_path instance_path (string_of_int index))
                schema item all_errors
            else [])
    | _ -> []
  in
  verbose_keyword_unit base_uri keyword_path instance_path ~children all_errors

and verbose_prefix_items_unit ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path schemas instance all_errors =
  let keyword_path = add_path schema_path "prefixItems" in
  let children =
    match instance with
    | `List items ->
        items |> list_indexed
        |> List.concat_map (fun (index, item) ->
            if index < List.length schemas then
              verbose_child_units ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri
                (add_path keyword_path (string_of_int index))
                (add_path instance_path (string_of_int index))
                (List.nth schemas index) item all_errors
            else [])
    | _ -> []
  in
  verbose_keyword_unit base_uri keyword_path instance_path ~children all_errors

and verbose_additional_items_unit ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path pairs
    (additional_schema : Yojson.Safe.t) instance all_errors =
  let keyword_path = add_path schema_path "additionalItems" in
  match (instance, List.assoc_opt "items" pairs) with
  | `List items, Some (`List item_schemas) ->
      let additional_items =
        items |> list_indexed
        |> List.filter (fun (index, _) -> index >= List.length item_schemas)
      in
      let children =
        match additional_schema with
        | `Bool false ->
            all_errors
            |> List.filter (fun (error : Error.t) ->
                error.schema_path = keyword_path
                && List.exists
                     (fun (index, _) ->
                       error.instance_path
                       = add_path instance_path (string_of_int index))
                     additional_items)
            |> List.map (detailed_output_unit_of_error base_uri)
        | `Bool true -> []
        | `Assoc _ ->
            additional_items
            |> List.concat_map (fun (index, item) ->
                verbose_child_units ~depth ~dynamic_ref_targets
                  ?recursive_ref_target evaluator base_uri keyword_path
                  (add_path instance_path (string_of_int index))
                  additional_schema item all_errors)
        | _ -> []
      in
      [
        verbose_keyword_unit base_uri keyword_path instance_path ~children
          all_errors;
      ]
  | _ -> []

and verbose_contains_unit ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path contains_schema instance
    all_errors =
  let keyword_path = add_path schema_path "contains" in
  let children =
    if errors_under keyword_path all_errors = [] then []
    else
      match instance with
      | `List items ->
          items |> list_indexed
          |> List.concat_map (fun (index, item) ->
              verbose_child_units ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri keyword_path
                (add_path instance_path (string_of_int index))
                contains_schema item all_errors)
      | _ -> []
  in
  verbose_keyword_unit base_uri keyword_path instance_path ~children all_errors

and verbose_dependencies_unit ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path dependencies instance
    all_errors =
  let keyword_path = add_path schema_path "dependencies" in
  let children =
    match instance with
    | `Assoc pairs ->
        let property_dependency_errors =
          all_errors
          |> List.filter (fun (error : Error.t) ->
              error.schema_path = keyword_path)
          |> List.map (detailed_output_unit_of_error base_uri)
        in
        let schema_dependency_children =
          dependencies
          |> List.concat_map (fun (trigger, dependency) ->
              match dependency with
              | `List _ -> []
              | dependency_schema when List.mem_assoc trigger pairs ->
                  verbose_child_units ~depth ~dynamic_ref_targets
                    ?recursive_ref_target evaluator base_uri
                    (add_path keyword_path trigger)
                    instance_path dependency_schema instance all_errors
              | _ -> [])
        in
        property_dependency_errors @ schema_dependency_children
    | _ -> []
  in
  [
    verbose_keyword_unit base_uri keyword_path instance_path ~children
      all_errors;
  ]

and verbose_dependent_schemas_unit ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path schemas
    instance all_errors =
  let keyword_path = add_path schema_path "dependentSchemas" in
  let children =
    match instance with
    | `Assoc pairs ->
        schemas
        |> List.concat_map (fun (trigger, schema) ->
            if List.mem_assoc trigger pairs then
              verbose_child_units ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri
                (add_path keyword_path trigger)
                instance_path schema instance all_errors
            else [])
    | _ -> []
  in
  verbose_keyword_unit base_uri keyword_path instance_path ~children all_errors

and verbose_property_names_unit ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path
    property_name_schema instance all_errors =
  let keyword_path = add_path schema_path "propertyNames" in
  let children =
    match instance with
    | `Assoc pairs ->
        pairs
        |> List.concat_map (fun (name, _) ->
            verbose_child_units ~depth ~dynamic_ref_targets
              ?recursive_ref_target evaluator base_uri keyword_path
              (add_path instance_path name)
              property_name_schema (`String name) all_errors)
    | _ -> []
  in
  verbose_keyword_unit base_uri keyword_path instance_path ~children all_errors

and verbose_evaluated_properties evaluator base_uri instance_path pairs instance
    =
  match instance with
  | `Assoc instance_pairs ->
      let properties =
        match List.assoc_opt "properties" pairs with
        | Some (`Assoc props) -> props
        | _ -> []
      in
      let property_names = List.map fst properties in
      let property_evaluated =
        properties
        |> List.filter_map (fun (name, schema) ->
            match List.assoc_opt name instance_pairs with
            | Some value
              when schema_valid_at evaluator base_uri schema value
                     (add_path instance_path name) ->
                Some name
            | _ -> None)
      in
      let patterns =
        match List.assoc_opt "patternProperties" pairs with
        | Some (`Assoc pattern_schemas) ->
            List.filter_map
              (fun (pattern, schema) ->
                match Regex.compile pattern with
                | Ok re -> Some (pattern, re, schema)
                | Error _ -> None)
              pattern_schemas
        | _ -> []
      in
      let pattern_evaluated =
        instance_pairs
        |> List.concat_map (fun (name, value) ->
            patterns
            |> List.filter_map (fun (_, re, schema) ->
                if
                  Regex.matches re name
                  && schema_valid_at evaluator base_uri schema value
                       (add_path instance_path name)
                then Some name
                else None))
      in
      let matched_by_known name =
        List.mem name property_names
        || List.exists (fun (_, re, _) -> Regex.matches re name) patterns
      in
      let additional_evaluated =
        match List.assoc_opt "additionalProperties" pairs with
        | Some (`Bool true) ->
            instance_pairs
            |> List.filter_map (fun (name, _) ->
                if matched_by_known name then None else Some name)
        | Some (`Bool false) | None -> []
        | Some schema ->
            instance_pairs
            |> List.filter_map (fun (name, value) ->
                if matched_by_known name then None
                else if
                  schema_valid_at evaluator base_uri schema value
                    (add_path instance_path name)
                then Some name
                else None)
      in
      List.fold_left
        (fun acc name -> if List.mem name acc then acc else name :: acc)
        []
        (property_evaluated @ pattern_evaluated @ additional_evaluated)
  | _ -> []

and verbose_unevaluated_properties_unit ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path pairs
    schema instance all_errors =
  let keyword_path = add_path schema_path "unevaluatedProperties" in
  let evaluated =
    verbose_evaluated_properties evaluator base_uri instance_path pairs instance
  in
  let children =
    match instance with
    | `Assoc instance_pairs ->
        instance_pairs
        |> List.concat_map (fun (name, value) ->
            if List.mem name evaluated then []
            else
              verbose_child_units ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri keyword_path
                (add_path instance_path name)
                schema value all_errors)
    | _ -> []
  in
  verbose_keyword_unit base_uri keyword_path instance_path ~children all_errors

and verbose_evaluated_items evaluator base_uri instance_path pairs instance =
  match instance with
  | `List items ->
      let indexed = list_indexed items in
      let add_unique_int value values =
        if List.mem value values then values else value :: values
      in
      let prefix_evaluated, prefix_len =
        match List.assoc_opt "prefixItems" pairs with
        | Some (`List schemas) when evaluator.draft_rank >= 2020 ->
            let evaluated =
              indexed
              |> List.filter_map (fun (index, item) ->
                  if
                    index < List.length schemas
                    && schema_valid_at evaluator base_uri
                         (List.nth schemas index) item
                         (add_path instance_path (string_of_int index))
                  then Some index
                  else None)
            in
            (evaluated, Some (List.length schemas))
        | _ -> ([], None)
      in
      let item_evaluated =
        match List.assoc_opt "items" pairs with
        | Some (`List schemas) ->
            indexed
            |> List.filter_map (fun (index, item) ->
                if
                  index < List.length schemas
                  && schema_valid_at evaluator base_uri (List.nth schemas index)
                       item
                       (add_path instance_path (string_of_int index))
                then Some index
                else None)
        | Some ((`Assoc _ | `Bool _) as schema) ->
            let start = match prefix_len with Some n -> n | None -> 0 in
            indexed
            |> List.filter_map (fun (index, item) ->
                if
                  index >= start
                  && schema_valid_at evaluator base_uri schema item
                       (add_path instance_path (string_of_int index))
                then Some index
                else None)
        | _ -> []
      in
      let contains_evaluated =
        match List.assoc_opt "contains" pairs with
        | Some schema ->
            indexed
            |> List.filter_map (fun (index, item) ->
                if
                  schema_valid_at evaluator base_uri schema item
                    (add_path instance_path (string_of_int index))
                then Some index
                else None)
        | None -> []
      in
      List.fold_left
        (fun acc index -> add_unique_int index acc)
        []
        (prefix_evaluated @ item_evaluated @ contains_evaluated)
  | _ -> []

and verbose_unevaluated_items_unit ~depth ~dynamic_ref_targets
    ?recursive_ref_target evaluator base_uri schema_path instance_path pairs
    schema instance all_errors =
  let keyword_path = add_path schema_path "unevaluatedItems" in
  let evaluated =
    verbose_evaluated_items evaluator base_uri instance_path pairs instance
  in
  let children =
    match instance with
    | `List items ->
        items |> list_indexed
        |> List.concat_map (fun (index, item) ->
            if List.mem index evaluated then []
            else
              verbose_child_units ~depth ~dynamic_ref_targets
                ?recursive_ref_target evaluator base_uri keyword_path
                (add_path instance_path (string_of_int index))
                schema item all_errors)
    | _ -> []
  in
  verbose_keyword_unit base_uri keyword_path instance_path ~children all_errors

and verbose_reference_units ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri local_base_uri schema_path instance_path pairs instance
    all_errors =
  let reference_unit keyword enabled acc =
    if not enabled then acc
    else
      match List.assoc_opt keyword pairs with
      | Some (`String ref_str) ->
          let keyword_path = add_path schema_path keyword in
          let resolved =
            resolve_ref_uri evaluator base_uri local_base_uri
              dynamic_ref_targets recursive_ref_target keyword ref_str
          in
          let children =
            match
              Registry.resolve_with_base_and_path evaluator.registry resolved
            with
            | Some (target_schema, target_base, target_path) ->
                verbose_child_units ~depth ~dynamic_ref_targets
                  ?recursive_ref_target evaluator target_base target_path
                  instance_path target_schema instance all_errors
            | None -> []
          in
          acc
          @ [
              verbose_keyword_unit local_base_uri keyword_path instance_path
                ~children all_errors;
            ]
      | _ -> acc
  in
  [] |> reference_unit "$ref" true
  |> reference_unit "$recursiveRef" evaluator.config.recursive_ref_enabled
  |> reference_unit "$dynamicRef" evaluator.config.dynamic_ref_enabled

and verbose_conditional_units ~depth ~dynamic_ref_targets ?recursive_ref_target
    evaluator base_uri schema_path instance_path pairs if_schema instance
    all_errors =
  let if_path = add_path schema_path "if" in
  let if_valid =
    schema_valid_at evaluator base_uri if_schema instance instance_path
  in
  let if_children =
    if if_valid then
      verbose_child_units ~depth ~dynamic_ref_targets ?recursive_ref_target
        evaluator base_uri if_path instance_path if_schema instance all_errors
    else []
  in
  let if_units =
    if if_valid then
      [
        verbose_keyword_unit base_uri if_path instance_path
          ~children:if_children all_errors;
      ]
    else []
  in
  let branch_keyword = if if_valid then "then" else "else" in
  let branch_units =
    match List.assoc_opt branch_keyword pairs with
    | Some ((`Assoc _ | `Bool _) as branch_schema) ->
        let branch_path = add_path schema_path branch_keyword in
        let children =
          verbose_child_units ~depth ~dynamic_ref_targets ?recursive_ref_target
            evaluator base_uri branch_path instance_path branch_schema instance
            all_errors
        in
        [
          verbose_keyword_unit base_uri branch_path instance_path ~children
            all_errors;
        ]
    | _ -> []
  in
  if_units @ branch_units

let schema_errors_at evaluator base_uri schema_path schema instance
    instance_path =
  let validator =
    Compiler.compile evaluator.config evaluator.registry ~base_uri ~schema_path
      schema
  in
  validator instance instance_path

let output_unit_list = function None -> [] | Some unit -> [ unit ]

let error_consumed_by consumed_paths (error : error) =
  List.exists
    (fun consumed_path -> path_has_prefix consumed_path error.schema_path)
    consumed_paths

let detailed_keyword_unit base_uri keyword_path instance_path raw_errors
    children =
  let direct_error =
    List.find_opt
      (fun (error : Error.t) -> error.schema_path = keyword_path)
      raw_errors
  in
  match (direct_error, children) with
  | None, [] -> None
  | Some error, [] -> Some (detailed_output_unit_of_error base_uri error)
  | _, _ :: _ ->
      let absolute_keyword_location =
        absolute_keyword_location base_uri keyword_path
      in
      let error =
        Option.map (fun (error : Error.t) -> error.message) direct_error
      in
      let instance_location =
        match direct_error with
        | Some error -> error.instance_path
        | None -> instance_path
      in
      Some
        (output_unit ~valid:false ~keyword_location:keyword_path
           ?absolute_keyword_location ~instance_location ?error ~errors:children
           ())

let rec detailed_output_units_for_schema ?(depth = 32) evaluator base_uri
    schema_path instance_path schema instance raw_errors =
  if depth <= 0 then
    List.map (detailed_output_unit_of_error base_uri) raw_errors
  else
    let grouped_units, consumed_paths =
      detailed_group_units ~depth evaluator base_uri schema_path instance_path
        schema instance raw_errors
    in
    let fallback_units =
      raw_errors
      |> List.filter (fun error -> not (error_consumed_by consumed_paths error))
      |> List.map (detailed_output_unit_of_error base_uri)
    in
    grouped_units @ fallback_units

and detailed_child_units ~depth evaluator base_uri schema_path instance_path
    schema instance =
  let raw_errors =
    schema_errors_at evaluator base_uri schema_path schema instance
      instance_path
  in
  detailed_output_units_for_schema ~depth:(depth - 1) evaluator base_uri
    schema_path instance_path schema instance raw_errors
  |> List.filter (fun unit -> path_has_prefix schema_path unit.keyword_location)

and detailed_group_units ~depth evaluator base_uri schema_path instance_path
    schema instance raw_errors =
  match schema with
  | `Assoc pairs ->
      let local_base_uri = schema_local_base evaluator base_uri pairs in
      pairs
      |> List.concat_map
           (detailed_group_units_for_pair ~depth evaluator local_base_uri
              schema_path instance_path pairs instance raw_errors)
      |> fun units ->
      let consumed_paths = List.map (fun unit -> unit.keyword_location) units in
      (units, consumed_paths)
  | _ -> ([], [])

and detailed_group_units_for_pair ~depth evaluator base_uri schema_path
    instance_path pairs instance raw_errors (keyword, value) =
  let keyword_path = add_path schema_path keyword in
  let children =
    match (keyword, value) with
    | "properties", `Assoc prop_schemas ->
        detailed_property_children ~depth evaluator base_uri keyword_path
          instance_path prop_schemas instance
    | "patternProperties", `Assoc pattern_schemas ->
        detailed_pattern_property_children ~depth evaluator base_uri
          keyword_path instance_path pattern_schemas instance
    | "additionalProperties", ((`Assoc _ | `Bool _) as schema) ->
        detailed_additional_property_children ~depth evaluator base_uri
          schema_path keyword_path instance_path pairs schema instance
    | "items", ((`Assoc _ | `Bool _ | `List _) as schema) ->
        detailed_item_children ~depth evaluator base_uri schema_path
          keyword_path instance_path pairs schema instance
    | "prefixItems", `List schemas ->
        detailed_prefix_item_children ~depth evaluator base_uri keyword_path
          instance_path schemas instance
    | "contains", ((`Assoc _ | `Bool _) as schema) ->
        if errors_under keyword_path (flatten_errors raw_errors) = [] then []
        else
          detailed_contains_children ~depth evaluator base_uri keyword_path
            instance_path schema instance
    | "dependentSchemas", `Assoc schemas ->
        detailed_dependent_schema_children ~depth evaluator base_uri
          keyword_path instance_path schemas instance
    | "propertyNames", ((`Assoc _ | `Bool _) as schema) ->
        detailed_property_name_children ~depth evaluator base_uri keyword_path
          instance_path schema instance
    | "unevaluatedProperties", ((`Assoc _ | `Bool _) as schema) ->
        detailed_unevaluated_property_children ~depth evaluator base_uri
          keyword_path instance_path pairs schema instance
    | "unevaluatedItems", ((`Assoc _ | `Bool _) as schema) ->
        detailed_unevaluated_item_children ~depth evaluator base_uri
          keyword_path instance_path pairs schema instance
    | _ -> []
  in
  detailed_keyword_unit base_uri keyword_path instance_path raw_errors children
  |> output_unit_list

and detailed_property_children ~depth evaluator base_uri keyword_path
    instance_path prop_schemas instance =
  match instance with
  | `Assoc instance_pairs ->
      prop_schemas
      |> List.concat_map (fun (name, prop_schema) ->
          match List.assoc_opt name instance_pairs with
          | Some value ->
              detailed_child_units ~depth evaluator base_uri
                (add_path keyword_path name)
                (add_path instance_path name)
                prop_schema value
          | None -> [])
  | _ -> []

and detailed_pattern_property_children ~depth evaluator base_uri keyword_path
    instance_path pattern_schemas instance =
  let compiled_patterns =
    pattern_schemas
    |> List.filter_map (fun (pattern, schema) ->
        match Regex.compile pattern with
        | Ok re -> Some (pattern, re, schema)
        | Error _ -> None)
  in
  match instance with
  | `Assoc instance_pairs ->
      instance_pairs
      |> List.concat_map (fun (name, value) ->
          compiled_patterns
          |> List.concat_map (fun (pattern, re, schema) ->
              if Regex.matches re name then
                detailed_child_units ~depth evaluator base_uri
                  (add_path keyword_path pattern)
                  (add_path instance_path name)
                  schema value
              else []))
  | _ -> []

and detailed_additional_property_children ~depth evaluator base_uri _schema_path
    keyword_path instance_path pairs schema instance =
  match (instance, schema) with
  | `Assoc instance_pairs, (`Assoc _ | `Bool true) ->
      let property_names =
        match List.assoc_opt "properties" pairs with
        | Some (`Assoc props) -> List.map fst props
        | _ -> []
      in
      let patterns =
        match List.assoc_opt "patternProperties" pairs with
        | Some (`Assoc pattern_schemas) ->
            pattern_schemas
            |> List.filter_map (fun (pattern, _) ->
                match Regex.compile pattern with
                | Ok re -> Some re
                | Error _ -> None)
        | _ -> []
      in
      let is_additional name =
        not
          (List.mem name property_names
          || List.exists (fun re -> Regex.matches re name) patterns)
      in
      instance_pairs
      |> List.concat_map (fun (name, value) ->
          if is_additional name then
            detailed_child_units ~depth evaluator base_uri keyword_path
              (add_path instance_path name)
              schema value
          else [])
  | _, _ -> []

and detailed_item_children ~depth evaluator base_uri _schema_path keyword_path
    instance_path pairs schema instance =
  match (instance, schema) with
  | `List items, `List schemas ->
      items |> list_indexed
      |> List.concat_map (fun (index, item) ->
          if index < List.length schemas then
            detailed_child_units ~depth evaluator base_uri
              (add_path keyword_path (string_of_int index))
              (add_path instance_path (string_of_int index))
              (List.nth schemas index) item
          else [])
  | `List items, ((`Assoc _ | `Bool _) as item_schema) ->
      let start =
        if evaluator.draft_rank >= 2020 then
          match List.assoc_opt "prefixItems" pairs with
          | Some (`List schemas) -> List.length schemas
          | _ -> 0
        else 0
      in
      items |> list_indexed
      |> List.concat_map (fun (index, item) ->
          if index >= start then
            detailed_child_units ~depth evaluator base_uri keyword_path
              (add_path instance_path (string_of_int index))
              item_schema item
          else [])
  | _ -> []

and detailed_prefix_item_children ~depth evaluator base_uri keyword_path
    instance_path schemas instance =
  match instance with
  | `List items ->
      items |> list_indexed
      |> List.concat_map (fun (index, item) ->
          if index < List.length schemas then
            detailed_child_units ~depth evaluator base_uri
              (add_path keyword_path (string_of_int index))
              (add_path instance_path (string_of_int index))
              (List.nth schemas index) item
          else [])
  | _ -> []

and detailed_contains_children ~depth evaluator base_uri keyword_path
    instance_path schema instance =
  match instance with
  | `List items ->
      items |> list_indexed
      |> List.concat_map (fun (index, item) ->
          detailed_child_units ~depth evaluator base_uri keyword_path
            (add_path instance_path (string_of_int index))
            schema item)
  | _ -> []

and detailed_dependent_schema_children ~depth evaluator base_uri keyword_path
    instance_path schemas instance =
  match instance with
  | `Assoc pairs ->
      schemas
      |> List.concat_map (fun (trigger, schema) ->
          if List.mem_assoc trigger pairs then
            detailed_child_units ~depth evaluator base_uri
              (add_path keyword_path trigger)
              instance_path schema instance
          else [])
  | _ -> []

and detailed_property_name_children ~depth evaluator base_uri keyword_path
    instance_path schema instance =
  match instance with
  | `Assoc pairs ->
      pairs
      |> List.concat_map (fun (name, _) ->
          detailed_child_units ~depth evaluator base_uri keyword_path
            (add_path instance_path name)
            schema (`String name))
  | _ -> []

and detailed_unevaluated_property_children ~depth evaluator base_uri
    keyword_path instance_path pairs schema instance =
  let evaluated =
    verbose_evaluated_properties evaluator base_uri instance_path pairs instance
  in
  match instance with
  | `Assoc instance_pairs ->
      instance_pairs
      |> List.concat_map (fun (name, value) ->
          if List.mem name evaluated then []
          else
            detailed_child_units ~depth evaluator base_uri keyword_path
              (add_path instance_path name)
              schema value)
  | _ -> []

and detailed_unevaluated_item_children ~depth evaluator base_uri keyword_path
    instance_path pairs schema instance =
  let evaluated =
    verbose_evaluated_items evaluator base_uri instance_path pairs instance
  in
  match instance with
  | `List items ->
      items |> list_indexed
      |> List.concat_map (fun (index, item) ->
          if List.mem index evaluated then []
          else
            detailed_child_units ~depth evaluator base_uri keyword_path
              (add_path instance_path (string_of_int index))
              schema item)
  | _ -> []

let output_json evaluator format ~valid ~errors ~annotations instance =
  match format with
  | Flag -> `Assoc [ ("valid", `Bool valid) ]
  | Basic ->
      let root_unit =
        output_unit ~valid ~keyword_location:Json_pointer.empty
          ~instance_location:Json_pointer.empty
          ~errors:
            (List.concat_map
               (basic_output_units_of_error evaluator.base_uri)
               errors)
          ~annotations:(List.map output_unit_of_annotation annotations)
          ()
      in
      json_of_root_output_unit root_unit
  | Detailed ->
      let child_units =
        detailed_output_units_for_schema evaluator evaluator.base_uri
          Json_pointer.empty Json_pointer.empty evaluator.schema instance errors
      in
      let root_unit =
        output_unit ~valid ~keyword_location:Json_pointer.empty
          ~instance_location:Json_pointer.empty ~errors:child_units
          ~annotations:(List.map output_unit_of_annotation annotations)
          ()
      in
      json_of_root_output_unit root_unit
  | Verbose ->
      let all_errors = flatten_errors errors in
      let child_units =
        verbose_output_units evaluator evaluator.base_uri Json_pointer.empty
          Json_pointer.empty evaluator.schema instance all_errors
      in
      let fallback_errors =
        List.concat_map (basic_output_units_of_error evaluator.base_uri) errors
      in
      let root_unit =
        output_unit ~valid ~keyword_location:Json_pointer.empty
          ~instance_location:Json_pointer.empty ()
      in
      let root_unit =
        match (child_units, annotations, valid) with
        | _, _, false ->
            {
              root_unit with
              errors =
                (if child_units = [] then fallback_errors else child_units);
            }
        | _, _, true ->
            {
              root_unit with
              annotations =
                child_units @ List.map output_unit_of_annotation annotations;
            }
      in
      json_of_root_output_unit root_unit

let evaluate evaluator instance =
  let errors = evaluator.validator instance Json_pointer.empty in
  let valid = errors = [] in
  let annotations =
    if valid then
      collect_annotations evaluator evaluator.base_uri Json_pointer.empty
        Json_pointer.empty evaluator.schema instance
    else []
  in
  {
    valid;
    errors;
    annotations;
    output =
      (fun format ->
        output_json evaluator format ~valid ~errors ~annotations instance);
  }

let compile_result_with_profile ~schema_dialect ~id_keyword
    ~allow_boolean_schemas ~ref_siblings_apply ~recursive_ref_enabled
    ~recursive_ref_target ~dynamic_ref_enabled ~dynamic_ref_targets
    ~select_config ~draft_rank keywords ?format_assertion ?base_uri ?retriever
    schema_json =
  let registry, config, input_base_uri =
    registry_and_config_with_profile ~schema_dialect ~id_keyword
      ~allow_boolean_schemas ~ref_siblings_apply ~recursive_ref_enabled
      ~recursive_ref_target ~dynamic_ref_enabled ~dynamic_ref_targets
      ~select_config keywords ?format_assertion ?base_uri ?retriever schema_json
  in
  let validator =
    Compiler.compile config registry ~base_uri:input_base_uri schema_json
  in
  let base_uri = effective_root_base ~id_keyword input_base_uri schema_json in
  let compile_schema ?base_uri schema =
    let base_uri =
      match base_uri with Some uri -> uri | None -> input_base_uri
    in
    Compiler.compile config registry ~base_uri schema
  in
  {
    validator;
    schema = schema_json;
    base_uri;
    registry;
    config;
    id_keyword;
    draft_rank;
    compile_schema;
  }

let compile_result_draft03 ?format_assertion ?base_uri ?retriever schema_json =
  compile_result_with_profile ~schema_dialect:Registry.draft03_schema_dialect
    ~id_keyword:"id" ~allow_boolean_schemas:false ~ref_siblings_apply:false
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(fun config _ -> config)
    ~draft_rank:3 Draft03_keywords.all_keywords ?format_assertion ?base_uri
    ?retriever schema_json

let compile_result_draft04 ?format_assertion ?base_uri ?retriever schema_json =
  compile_result_with_profile ~schema_dialect:Registry.draft04_schema_dialect
    ~id_keyword:"id" ~allow_boolean_schemas:false ~ref_siblings_apply:false
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(fun config _ -> config)
    ~draft_rank:4 Draft04_keywords.all_keywords ?format_assertion ?base_uri
    ?retriever schema_json

let compile_result_draft06 ?format_assertion ?base_uri ?retriever schema_json =
  compile_result_with_profile ~schema_dialect:Registry.draft06_schema_dialect
    ~id_keyword:"$id" ~allow_boolean_schemas:true ~ref_siblings_apply:false
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(fun config _ -> config)
    ~draft_rank:6 Draft06_keywords.all_keywords ?format_assertion ?base_uri
    ?retriever schema_json

let compile_result_draft07 ?format_assertion ?base_uri ?retriever schema_json =
  compile_result_with_profile ~schema_dialect:Registry.draft07_schema_dialect
    ~id_keyword:"$id" ~allow_boolean_schemas:true ~ref_siblings_apply:false
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(draft07_select_config ?retriever)
    ~draft_rank:7 Draft07_keywords.all_keywords ?format_assertion ?base_uri
    ?retriever schema_json

let compile_result_draft2019_09 ?format_assertion ?base_uri ?retriever
    schema_json =
  let keywords =
    Draft2019_09_keywords.keywords_for_schema ?retriever schema_json
  in
  compile_result_with_profile
    ~schema_dialect:Registry.draft2019_09_schema_dialect ~id_keyword:"$id"
    ~allow_boolean_schemas:true ~ref_siblings_apply:true
    ~recursive_ref_enabled:true ~recursive_ref_target:None
    ~dynamic_ref_enabled:false ~dynamic_ref_targets:[]
    ~select_config:(draft2019_09_select_config ?retriever)
    ~draft_rank:2019 keywords ?format_assertion ?base_uri ?retriever schema_json

let compile_result_draft2020_12 ?format_assertion ?base_uri ?retriever
    schema_json =
  let keywords =
    Draft2020_12_keywords.keywords_for_schema ?format_assertion ?retriever
      schema_json
  in
  compile_result_with_profile
    ~schema_dialect:Registry.draft2020_12_schema_dialect ~id_keyword:"$id"
    ~allow_boolean_schemas:true ~ref_siblings_apply:true
    ~recursive_ref_enabled:false ~recursive_ref_target:None
    ~dynamic_ref_enabled:true ~dynamic_ref_targets:[]
    ~select_config:(draft2020_12_select_config ?retriever)
    ~draft_rank:2020 keywords ?format_assertion ?base_uri ?retriever schema_json

module Draft03 : LAYER = struct
  let compile = compile_draft03 Draft03_keywords.all_keywords
  let validate = run_validate
  let is_valid = run_is_valid
  let compile_result = compile_result_draft03
  let evaluate = evaluate
  let default_schema_uri = "http://json-schema.org/draft-03/schema"

  let validate_schema =
    validate_schema_with_profile ~schema_dialect:Registry.draft03_schema_dialect
      ~default_schema_uri

  let is_valid_schema =
    is_valid_schema_with_profile ~schema_dialect:Registry.draft03_schema_dialect
      ~default_schema_uri
end

module Draft04 : LAYER = struct
  let compile = compile_draft04 Draft04_keywords.all_keywords
  let validate = run_validate
  let is_valid = run_is_valid
  let compile_result = compile_result_draft04
  let evaluate = evaluate
  let default_schema_uri = "http://json-schema.org/draft-04/schema"

  let validate_schema =
    validate_schema_with_profile ~schema_dialect:Registry.draft04_schema_dialect
      ~default_schema_uri

  let is_valid_schema =
    is_valid_schema_with_profile ~schema_dialect:Registry.draft04_schema_dialect
      ~default_schema_uri
end

module Draft06 : LAYER = struct
  let compile = compile_draft06 Draft06_keywords.all_keywords
  let validate = run_validate
  let is_valid = run_is_valid
  let compile_result = compile_result_draft06
  let evaluate = evaluate
  let default_schema_uri = "http://json-schema.org/draft-06/schema"

  let validate_schema =
    validate_schema_with_profile ~schema_dialect:Registry.draft06_schema_dialect
      ~default_schema_uri

  let is_valid_schema =
    is_valid_schema_with_profile ~schema_dialect:Registry.draft06_schema_dialect
      ~default_schema_uri
end

module Draft07 : LAYER = struct
  let compile = compile_draft07
  let validate = run_validate
  let is_valid = run_is_valid
  let compile_result = compile_result_draft07
  let evaluate = evaluate
  let default_schema_uri = "http://json-schema.org/draft-07/schema"

  let validate_schema =
    validate_schema_with_profile ~schema_dialect:Registry.draft07_schema_dialect
      ~default_schema_uri

  let is_valid_schema =
    is_valid_schema_with_profile ~schema_dialect:Registry.draft07_schema_dialect
      ~default_schema_uri
end

module Draft2019_09 : LAYER = struct
  let compile = compile_draft2019_09
  let validate = run_validate
  let is_valid = run_is_valid
  let compile_result = compile_result_draft2019_09
  let evaluate = evaluate
  let default_schema_uri = "https://json-schema.org/draft/2019-09/schema"

  let validate_schema =
    validate_schema_with_profile
      ~schema_dialect:Registry.draft2019_09_schema_dialect ~default_schema_uri

  let is_valid_schema =
    is_valid_schema_with_profile
      ~schema_dialect:Registry.draft2019_09_schema_dialect ~default_schema_uri
end

module Draft2020_12 : LAYER = struct
  let compile = compile_draft2020_12
  let validate = run_validate
  let is_valid = run_is_valid
  let compile_result = compile_result_draft2020_12
  let evaluate = evaluate
  let default_schema_uri = "https://json-schema.org/draft/2020-12/schema"

  let validate_schema =
    validate_schema_with_profile
      ~schema_dialect:Registry.draft2020_12_schema_dialect ~default_schema_uri

  let is_valid_schema =
    is_valid_schema_with_profile
      ~schema_dialect:Registry.draft2020_12_schema_dialect ~default_schema_uri
end
