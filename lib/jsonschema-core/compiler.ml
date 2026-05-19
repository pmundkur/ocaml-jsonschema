(** Schema compiler — transforms JSON Schema into validator functions. *)

type config = {
  keywords : keyword_compiler list;
  format_assertion : bool;
  id_keyword : string;
  allow_boolean_schemas : bool;
  ref_siblings_apply : bool;
  recursive_ref_enabled : bool;
  recursive_ref_target : Uri.t option;
  dynamic_ref_enabled : bool;
  dynamic_ref_targets : (string * Uri.t) list;
  select_config : config -> Yojson.Safe.t -> config;
}

and keyword_compiler = {
  keyword : string;
  compile : context -> Yojson.Safe.t -> Registry.validator option;
}

and context = {
  config : config;
  registry : Registry.t;
  base_uri : Uri.t;
  schema_path : Json_pointer.t;
  schema_obj : Yojson.Safe.t;
  compile_sub :
    ?schema_path:Json_pointer.t -> Yojson.Safe.t -> Registry.validator;
}

let select_same_config config _schema_json = config

let default_config =
  {
    keywords = [];
    format_assertion = false;
    id_keyword = "$id";
    allow_boolean_schemas = true;
    ref_siblings_apply = false;
    recursive_ref_enabled = false;
    recursive_ref_target = None;
    dynamic_ref_enabled = false;
    dynamic_ref_targets = [];
    select_config = select_same_config;
  }

let dynamic_targets_cache_key targets =
  targets
  |> List.map (fun (name, uri) -> name ^ "=" ^ Uri.to_string uri)
  |> String.concat ";"

let add_dynamic_resource_targets reg resource_uri targets =
  Registry.dynamic_anchors_for_resource reg resource_uri
  |> List.fold_left
       (fun acc (name, uri) ->
         if List.mem_assoc name acc then acc else acc @ [ (name, uri) ])
       targets

let dynamic_ref_plain_name ref_str =
  let uri = Uri.of_string ref_str in
  match Uri_util.fragment uri with
  | Some name when name <> "" && name.[0] <> '/' -> Some name
  | _ -> None

let has_string_member name pairs =
  match List.assoc_opt name pairs with Some (`String _) -> true | _ -> false

let should_select_config config schema_path pairs =
  schema_path = Json_pointer.empty || has_string_member config.id_keyword pairs

let rec compile config reg ?(base_uri = Uri.empty)
    ?(schema_path = Json_pointer.empty) schema_json =
  match schema_json with
  | `Bool true -> fun _instance _path -> []
  | `Bool false ->
      if config.allow_boolean_schemas then fun _instance path ->
        [
          Error.make ~instance_path:path ~schema_path ~keyword:"false"
            "false schema always fails";
        ]
      else fun _instance _path -> []
  | `Assoc pairs ->
      let config =
        if should_select_config config schema_path pairs then
          config.select_config config schema_json
        else config
      in
      compile_obj config reg base_uri schema_path pairs schema_json
  | _ -> fun _instance _path -> []

and compile_obj config reg base_uri schema_path pairs schema_json =
  let has_local_id = List.mem_assoc config.id_keyword pairs in
  let local_base_uri =
    match List.assoc_opt config.id_keyword pairs with
    | Some (`String id_str) ->
        let id_uri = Uri.of_string id_str in
        let resolved = Uri_util.resolve ~base:base_uri id_uri in
        if Uri_util.fragment id_uri <> None && Uri.path id_uri = "" then
          base_uri
        else Uri_util.without_fragment resolved
    | _ -> base_uri
  in
  let recursive_ref_target =
    match List.assoc_opt "$recursiveAnchor" pairs with
    | Some (`Bool true) -> (
        match config.recursive_ref_target with
        | Some _ as target -> target
        | None -> Some local_base_uri)
    | _ when has_local_id -> None
    | _ -> config.recursive_ref_target
  in
  let config = { config with recursive_ref_target } in
  let dynamic_ref_targets =
    if config.dynamic_ref_enabled then
      add_dynamic_resource_targets reg local_base_uri config.dynamic_ref_targets
    else config.dynamic_ref_targets
  in
  let config = { config with dynamic_ref_targets } in
  match List.assoc_opt "$ref" pairs with
  | Some (`String ref_str) when not config.ref_siblings_apply ->
      (* Draft-07 and earlier: $ref ignores sibling keywords. *)
      compile_ref config reg base_uri
        (Json_pointer.append schema_path "$ref")
        ref_str
  | Some (`String ref_str) ->
      (* Draft 2019-09 and later: $ref is an applicator and siblings also apply. *)
      let ref_v =
        compile_ref config reg local_base_uri
          (Json_pointer.append schema_path "$ref")
          ref_str
      in
      let sibling_v =
        compile_keywords config reg local_base_uri schema_path
          (List.filter (fun (key, _) -> key <> "$ref") pairs)
          schema_json
      in
      fun instance path -> ref_v instance path @ sibling_v instance path
  | _ -> (
      match List.assoc_opt "$recursiveRef" pairs with
      | Some (`String ref_str) when config.recursive_ref_enabled ->
          let ref_v =
            match (config.recursive_ref_target, ref_str) with
            | Some target, "#" ->
                compile_resolved_ref config reg
                  (Uri.with_fragment target (Some ""))
                  (Json_pointer.append schema_path "$recursiveRef")
                  ref_str
            | _ ->
                compile_ref config reg local_base_uri
                  (Json_pointer.append schema_path "$recursiveRef")
                  ref_str
          in
          let sibling_v =
            compile_keywords config reg local_base_uri schema_path
              (List.filter (fun (key, _) -> key <> "$recursiveRef") pairs)
              schema_json
          in
          fun instance path -> ref_v instance path @ sibling_v instance path
      | _ -> (
          match List.assoc_opt "$dynamicRef" pairs with
          | Some (`String ref_str) when config.dynamic_ref_enabled ->
              let resolved =
                let ref_uri = Uri.of_string ref_str in
                Uri_util.resolve ~base:local_base_uri ref_uri
              in
              let ref_v =
                match dynamic_ref_plain_name ref_str with
                | Some name when Registry.is_dynamic_anchor_uri reg resolved
                  -> (
                    match List.assoc_opt name config.dynamic_ref_targets with
                    | Some target ->
                        compile_resolved_ref config reg target
                          (Json_pointer.append schema_path "$dynamicRef")
                          ref_str
                    | None ->
                        compile_resolved_ref config reg resolved
                          (Json_pointer.append schema_path "$dynamicRef")
                          ref_str)
                | None ->
                    compile_ref config reg local_base_uri
                      (Json_pointer.append schema_path "$dynamicRef")
                      ref_str
                | Some _ ->
                    compile_ref config reg local_base_uri
                      (Json_pointer.append schema_path "$dynamicRef")
                      ref_str
              in
              let sibling_v =
                compile_keywords config reg local_base_uri schema_path
                  (List.filter (fun (key, _) -> key <> "$dynamicRef") pairs)
                  schema_json
              in
              fun instance path -> ref_v instance path @ sibling_v instance path
          | _ ->
              compile_keywords config reg local_base_uri schema_path pairs
                schema_json))

and compile_ref config reg base_uri schema_path ref_str =
  let ref_uri = Uri.of_string ref_str in
  let resolved = Uri_util.resolve ~base:base_uri ref_uri in
  compile_resolved_ref config reg resolved schema_path ref_str

and compile_resolved_ref config reg resolved schema_path ref_str =
  let cache_uri =
    let with_recursive =
      match config.recursive_ref_target with
      | None -> resolved
      | Some target ->
          Uri.add_query_param' resolved
            ("__jsonschema_recursive_ref_target", Uri.to_string target)
    in
    match config.dynamic_ref_targets with
    | [] -> with_recursive
    | targets ->
        Uri.add_query_param' with_recursive
          ("__jsonschema_dynamic_ref_targets", dynamic_targets_cache_key targets)
  in
  match Registry.get_compiled reg cache_uri with
  | Some v -> v
  | None ->
      if Registry.is_compiling reg cache_uri then begin
        let proxy =
          ref (fun (_inst : Yojson.Safe.t) (_path : Json_pointer.t) -> [])
        in
        Registry.on_compiled reg cache_uri (fun v -> proxy := v);
        fun instance path -> !proxy instance path
      end
      else
        begin match Registry.resolve_with_base_and_path reg resolved with
        | Some (target_json, target_base, target_path) ->
            Registry.mark_compiling reg cache_uri;
            let v =
              compile config reg ~base_uri:target_base ~schema_path:target_path
                target_json
            in
            Registry.set_compiled reg cache_uri v;
            v
        | None ->
            fun _instance path ->
              [
                Error.make ~instance_path:path ~schema_path ~keyword:"$ref"
                  (Printf.sprintf "unresolved $ref: %s" ref_str);
              ]
        end

and compile_keywords config reg base_uri schema_path pairs schema_json =
  let compile_sub ?(schema_path = schema_path) sub_json =
    compile config reg ~base_uri ~schema_path sub_json
  in
  let ctx =
    {
      config;
      registry = reg;
      base_uri;
      schema_path;
      schema_obj = schema_json;
      compile_sub;
    }
  in
  let validators =
    List.filter_map
      (fun (key, value) ->
        List.find_opt (fun kc -> kc.keyword = key) config.keywords
        |> Option.map (fun kc ->
            let keyword_path = Json_pointer.append schema_path key in
            let compile_sub ?(schema_path = keyword_path) sub_json =
              compile config reg ~base_uri ~schema_path sub_json
            in
            let ctx = { ctx with schema_path = keyword_path; compile_sub } in
            kc.compile ctx value)
        |> Option.join)
      pairs
  in
  match validators with
  | [] -> fun _instance _path -> []
  | validators ->
      fun instance path -> List.concat_map (fun v -> v instance path) validators
