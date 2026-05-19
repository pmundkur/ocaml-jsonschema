(** Keywords: properties, patternProperties, additionalProperties,
    maxProperties, minProperties, required, dependencies, propertyNames (spec
    §6.5). *)

open Jsonschema_core

let compile_properties : Compiler.keyword_compiler =
  {
    keyword = "properties";
    compile =
      (fun ctx value ->
        match value with
        | `Assoc prop_schemas ->
            let compiled =
              List.map
                (fun (name, schema) ->
                  ( name,
                    ctx.compile_sub
                      ~schema_path:(Json_pointer.append ctx.schema_path name)
                      schema ))
                prop_schemas
            in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (name, v) ->
                        match List.assoc_opt name pairs with
                        | Some value -> v value (Json_pointer.append path name)
                        | None -> [])
                      compiled
                | _ -> [])
        | _ -> None);
  }

let compile_draft03_properties : Compiler.keyword_compiler =
  {
    keyword = "properties";
    compile =
      (fun ctx value ->
        match value with
        | `Assoc prop_schemas ->
            let compiled =
              List.map
                (fun (name, schema) ->
                  let required =
                    match schema with
                    | `Assoc pairs -> (
                        match List.assoc_opt "required" pairs with
                        | Some (`Bool true) -> true
                        | _ -> false)
                    | _ -> false
                  in
                  ( name,
                    required,
                    ctx.compile_sub
                      ~schema_path:(Json_pointer.append ctx.schema_path name)
                      schema ))
                prop_schemas
            in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (name, required, v) ->
                        match List.assoc_opt name pairs with
                        | Some value -> v value (Json_pointer.append path name)
                        | None when required ->
                            [
                              Error.make ~instance_path:path
                                ~schema_path:
                                  (Json_pointer.append ctx.schema_path name)
                                ~keyword:"required"
                                (Printf.sprintf "missing required property: %s"
                                   name);
                            ]
                        | None -> [])
                      compiled
                | _ -> [])
        | _ -> None);
  }

let compile_pattern_properties : Compiler.keyword_compiler =
  {
    keyword = "patternProperties";
    compile =
      (fun ctx value ->
        match value with
        | `Assoc pat_schemas ->
            let compiled =
              List.filter_map
                (fun (pattern, schema) ->
                  match Regex.compile pattern with
                  | Ok re ->
                      Some
                        ( re,
                          ctx.compile_sub
                            ~schema_path:
                              (Json_pointer.append ctx.schema_path pattern)
                            schema )
                  | Error _ -> None)
                pat_schemas
            in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (name, value) ->
                        List.concat_map
                          (fun (re, v) ->
                            if Regex.matches re name then
                              v value (Json_pointer.append path name)
                            else [])
                          compiled)
                      pairs
                | _ -> [])
        | _ -> None);
  }

let compile_additional_properties : Compiler.keyword_compiler =
  {
    keyword = "additionalProperties";
    compile =
      (fun ctx value ->
        (* Collect property names from "properties" *)
        let prop_names =
          match Schema.keyword "properties" (Schema.Obj ctx.schema_obj) with
          | Some (`Assoc pairs) -> List.map fst pairs
          | _ -> []
        in
        (* Collect patterns from "patternProperties" *)
        let patterns =
          match
            Schema.keyword "patternProperties" (Schema.Obj ctx.schema_obj)
          with
          | Some (`Assoc pairs) ->
              List.filter_map
                (fun (pat, _) ->
                  match Regex.compile pat with
                  | Ok re -> Some re
                  | Error _ -> None)
                pairs
          | _ -> []
        in
        let is_additional name =
          let matched_by_props = List.mem name prop_names in
          let matched_by_patterns =
            List.exists (fun re -> Regex.matches re name) patterns
          in
          not (matched_by_props || matched_by_patterns)
        in
        match value with
        | `Bool false ->
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (name, _) ->
                        if is_additional name then
                          [
                            Error.make
                              ~instance_path:(Json_pointer.append path name)
                              ~schema_path:ctx.schema_path
                              ~keyword:"additionalProperties"
                              "additional property not allowed";
                          ]
                        else [])
                      pairs
                | _ -> [])
        | `Bool true -> None
        | _ ->
            let sub_v = ctx.compile_sub value in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (name, v) ->
                        if is_additional name then
                          sub_v v (Json_pointer.append path name)
                        else [])
                      pairs
                | _ -> []));
  }

let compile_max_properties : Compiler.keyword_compiler =
  {
    keyword = "maxProperties";
    compile =
      (fun ctx value ->
        match Util.to_nonneg_int_bound value with
        | Some bound ->
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs
                  when Util.actual_greater_than_bound (List.length pairs) bound
                  ->
                    [
                      Error.make ~instance_path:path
                        ~schema_path:ctx.schema_path ~keyword:"maxProperties"
                        "too many properties";
                    ]
                | _ -> [])
        | None -> None);
  }

let compile_min_properties : Compiler.keyword_compiler =
  {
    keyword = "minProperties";
    compile =
      (fun ctx value ->
        match Util.to_nonneg_int_bound value with
        | Some bound ->
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs
                  when Util.actual_less_than_bound (List.length pairs) bound ->
                    [
                      Error.make ~instance_path:path
                        ~schema_path:ctx.schema_path ~keyword:"minProperties"
                        "too few properties";
                    ]
                | _ -> [])
        | None -> None);
  }

let compile_required : Compiler.keyword_compiler =
  {
    keyword = "required";
    compile =
      (fun ctx value ->
        match value with
        | `List names ->
            let required =
              List.filter_map (function `String s -> Some s | _ -> None) names
            in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun name ->
                        if List.mem_assoc name pairs then []
                        else
                          [
                            Error.make ~instance_path:path
                              ~schema_path:ctx.schema_path ~keyword:"required"
                              (Printf.sprintf "missing required property: %s"
                                 name);
                          ])
                      required
                | _ -> [])
        | _ -> None);
  }

let compile_dependencies : Compiler.keyword_compiler =
  {
    keyword = "dependencies";
    compile =
      (fun ctx value ->
        match value with
        | `Assoc deps ->
            let compiled =
              List.map
                (fun (prop, dep) ->
                  match dep with
                  | `List required_props ->
                      (* Property dependency *)
                      let names =
                        List.filter_map
                          (function `String s -> Some s | _ -> None)
                          required_props
                      in
                      (prop, `Props names)
                  | _ ->
                      (* Schema dependency *)
                      ( prop,
                        `Schema
                          (ctx.compile_sub
                             ~schema_path:
                               (Json_pointer.append ctx.schema_path prop)
                             dep) ))
                deps
            in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (prop, dep) ->
                        if not (List.mem_assoc prop pairs) then []
                        else
                          match dep with
                          | `Props required ->
                              List.concat_map
                                (fun name ->
                                  if List.mem_assoc name pairs then []
                                  else
                                    [
                                      Error.make ~instance_path:path
                                        ~schema_path:ctx.schema_path
                                        ~keyword:"dependencies"
                                        (Printf.sprintf "%s requires %s" prop
                                           name);
                                    ])
                                required
                          | `Schema v -> v instance path)
                      compiled
                | _ -> [])
        | _ -> None);
  }

let compile_draft03_dependencies : Compiler.keyword_compiler =
  {
    keyword = "dependencies";
    compile =
      (fun ctx value ->
        match value with
        | `Assoc deps ->
            let compiled =
              List.map
                (fun (prop, dep) ->
                  match dep with
                  | `String name -> (prop, `Props [ name ])
                  | `List required_props ->
                      let names =
                        List.filter_map
                          (function `String s -> Some s | _ -> None)
                          required_props
                      in
                      (prop, `Props names)
                  | _ ->
                      ( prop,
                        `Schema
                          (ctx.compile_sub
                             ~schema_path:
                               (Json_pointer.append ctx.schema_path prop)
                             dep) ))
                deps
            in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (prop, dep) ->
                        if not (List.mem_assoc prop pairs) then []
                        else
                          match dep with
                          | `Props required ->
                              List.concat_map
                                (fun name ->
                                  if List.mem_assoc name pairs then []
                                  else
                                    [
                                      Error.make ~instance_path:path
                                        ~schema_path:ctx.schema_path
                                        ~keyword:"dependencies"
                                        (Printf.sprintf "%s requires %s" prop
                                           name);
                                    ])
                                required
                          | `Schema v -> v instance path)
                      compiled
                | _ -> [])
        | _ -> None);
  }

let compile_property_names : Compiler.keyword_compiler =
  {
    keyword = "propertyNames";
    compile =
      (fun ctx value ->
        let sub_v = ctx.compile_sub value in
        Some
          (fun instance path ->
            match instance with
            | `Assoc pairs ->
                List.concat_map
                  (fun (name, _) ->
                    sub_v (`String name) (Json_pointer.append path name))
                  pairs
            | _ -> []));
  }

let compile_dependent_required : Compiler.keyword_compiler =
  {
    keyword = "dependentRequired";
    compile =
      (fun ctx value ->
        match value with
        | `Assoc deps ->
            let compiled =
              List.filter_map
                (fun (prop, dep) ->
                  match dep with
                  | `List required_props ->
                      let names =
                        List.filter_map
                          (function `String s -> Some s | _ -> None)
                          required_props
                      in
                      Some (prop, names)
                  | _ -> None)
                deps
            in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (prop, required) ->
                        if not (List.mem_assoc prop pairs) then []
                        else
                          List.concat_map
                            (fun name ->
                              if List.mem_assoc name pairs then []
                              else
                                [
                                  Error.make ~instance_path:path
                                    ~schema_path:ctx.schema_path
                                    ~keyword:"dependentRequired"
                                    (Printf.sprintf "%s requires %s" prop name);
                                ])
                            required)
                      compiled
                | _ -> [])
        | _ -> None);
  }

let compile_dependent_schemas : Compiler.keyword_compiler =
  {
    keyword = "dependentSchemas";
    compile =
      (fun ctx value ->
        match value with
        | `Assoc deps ->
            let compiled =
              List.map
                (fun (prop, schema) ->
                  ( prop,
                    ctx.compile_sub
                      ~schema_path:(Json_pointer.append ctx.schema_path prop)
                      schema ))
                deps
            in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    List.concat_map
                      (fun (prop, sub_v) ->
                        if List.mem_assoc prop pairs then sub_v instance path
                        else [])
                      compiled
                | _ -> [])
        | _ -> None);
  }

let add_unique x xs = if List.mem x xs then xs else x :: xs
let union_names xs ys = List.fold_left (fun acc x -> add_unique x acc) xs ys

let schema_local_base (ctx : Compiler.context) base_uri pairs =
  match List.assoc_opt ctx.config.id_keyword pairs with
  | Some (`String id_str) ->
      let id_uri = Uri.of_string id_str in
      let resolved = Uri_util.resolve ~base:base_uri id_uri in
      if Uri_util.fragment id_uri <> None && Uri.path id_uri = "" then base_uri
      else Uri_util.without_fragment resolved
  | _ -> base_uri

let compile_at (ctx : Compiler.context) base_uri schema =
  Compiler.compile ctx.config ctx.registry ~base_uri schema

let schema_valid_at (ctx : Compiler.context) base_uri schema instance path =
  let v = compile_at ctx base_uri schema in
  v instance path = []

let dynamic_ref_plain_name ref_str =
  let uri = Uri.of_string ref_str in
  match Uri_util.fragment uri with
  | Some name when name <> "" && name.[0] <> '/' -> Some name
  | _ -> None

let resolve_ref_uri (ctx : Compiler.context) base_uri keyword ref_str =
  match (keyword, ref_str, ctx.config.recursive_ref_target) with
  | "$recursiveRef", "#", Some target -> Uri.with_fragment target (Some "")
  | "$dynamicRef", _, _ when ctx.config.dynamic_ref_enabled -> (
      let ref_uri = Uri.of_string ref_str in
      let resolved = Uri_util.resolve ~base:base_uri ref_uri in
      match dynamic_ref_plain_name ref_str with
      | Some name when Registry.is_dynamic_anchor_uri ctx.registry resolved -> (
          match List.assoc_opt name ctx.config.dynamic_ref_targets with
          | Some target -> target
          | None -> resolved)
      | _ -> resolved)
  | _ ->
      let ref_uri = Uri.of_string ref_str in
      Uri_util.resolve ~base:base_uri ref_uri

let rec evaluated_properties_of_schema ?(include_unevaluated = true)
    ?(depth = 32) (ctx : Compiler.context) base_uri schema instance path =
  if depth <= 0 then []
  else
    match (schema, instance) with
    | `Assoc schema_pairs, `Assoc instance_pairs ->
        let base_uri = schema_local_base ctx base_uri schema_pairs in
        let collect_from_ref keyword acc =
          match List.assoc_opt keyword schema_pairs with
          | Some (`String ref_str) -> (
              let resolved = resolve_ref_uri ctx base_uri keyword ref_str in
              match Registry.resolve_with_base ctx.registry resolved with
              | Some (target_schema, target_base)
                when schema_valid_at ctx target_base target_schema instance path
                ->
                  union_names acc
                    (evaluated_properties_of_schema ~include_unevaluated:true
                       ~depth:(depth - 1) ctx target_base target_schema instance
                       path)
              | _ -> acc)
          | _ -> acc
        in
        let from_refs =
          [] |> collect_from_ref "$ref"
          |> collect_from_ref "$recursiveRef"
          |> collect_from_ref "$dynamicRef"
        in
        let property_names, property_annotations =
          match List.assoc_opt "properties" schema_pairs with
          | Some (`Assoc props) ->
              let names = List.map fst props in
              let annotations =
                List.fold_left
                  (fun acc (name, prop_schema) ->
                    match List.assoc_opt name instance_pairs with
                    | Some prop_value
                      when schema_valid_at ctx base_uri prop_schema prop_value
                             (Json_pointer.append path name) ->
                        add_unique name acc
                    | _ -> acc)
                  [] props
              in
              (names, annotations)
          | _ -> ([], [])
        in
        let pattern_entries =
          match List.assoc_opt "patternProperties" schema_pairs with
          | Some (`Assoc entries) ->
              List.filter_map
                (fun (pattern, prop_schema) ->
                  match Regex.compile pattern with
                  | Ok re -> Some (re, prop_schema)
                  | Error _ -> None)
                entries
          | _ -> []
        in
        let pattern_annotations =
          List.fold_left
            (fun acc (name, prop_value) ->
              List.fold_left
                (fun acc (re, prop_schema) ->
                  if
                    Regex.matches re name
                    && schema_valid_at ctx base_uri prop_schema prop_value
                         (Json_pointer.append path name)
                  then add_unique name acc
                  else acc)
                acc pattern_entries)
            [] instance_pairs
        in
        let matched_by_known_applicators name =
          List.mem name property_names
          || List.exists (fun (re, _) -> Regex.matches re name) pattern_entries
        in
        let additional_annotations =
          match List.assoc_opt "additionalProperties" schema_pairs with
          | Some (`Bool true) ->
              List.fold_left
                (fun acc (name, _) ->
                  if matched_by_known_applicators name then acc
                  else add_unique name acc)
                [] instance_pairs
          | Some (`Bool false) -> []
          | Some addl_schema ->
              List.fold_left
                (fun acc (name, prop_value) ->
                  if matched_by_known_applicators name then acc
                  else if
                    schema_valid_at ctx base_uri addl_schema prop_value
                      (Json_pointer.append path name)
                  then add_unique name acc
                  else acc)
                [] instance_pairs
          | _ -> []
        in
        let collect_schema_map keyword acc =
          match List.assoc_opt keyword schema_pairs with
          | Some (`Assoc deps) ->
              List.fold_left
                (fun acc (trigger, sub_schema) ->
                  if
                    List.mem_assoc trigger instance_pairs
                    && schema_valid_at ctx base_uri sub_schema instance path
                  then
                    union_names acc
                      (evaluated_properties_of_schema ~include_unevaluated:true
                         ~depth:(depth - 1) ctx base_uri sub_schema instance
                         path)
                  else acc)
                acc deps
          | _ -> acc
        in
        let collect_schema_array keyword acc =
          match List.assoc_opt keyword schema_pairs with
          | Some (`List schemas) ->
              List.fold_left
                (fun acc sub_schema ->
                  if schema_valid_at ctx base_uri sub_schema instance path then
                    union_names acc
                      (evaluated_properties_of_schema ~include_unevaluated:true
                         ~depth:(depth - 1) ctx base_uri sub_schema instance
                         path)
                  else acc)
                acc schemas
          | _ -> acc
        in
        let collect_one_of acc =
          match List.assoc_opt "oneOf" schema_pairs with
          | Some (`List schemas) -> (
              let passing =
                List.filter
                  (fun sub_schema ->
                    schema_valid_at ctx base_uri sub_schema instance path)
                  schemas
              in
              match passing with
              | [ sub_schema ] ->
                  union_names acc
                    (evaluated_properties_of_schema ~include_unevaluated:true
                       ~depth:(depth - 1) ctx base_uri sub_schema instance path)
              | _ -> acc)
          | _ -> acc
        in
        let collect_conditionals acc =
          match List.assoc_opt "if" schema_pairs with
          | Some if_schema -> (
              if schema_valid_at ctx base_uri if_schema instance path then
                let acc =
                  union_names acc
                    (evaluated_properties_of_schema ~include_unevaluated:true
                       ~depth:(depth - 1) ctx base_uri if_schema instance path)
                in
                match List.assoc_opt "then" schema_pairs with
                | Some then_schema
                  when schema_valid_at ctx base_uri then_schema instance path ->
                    union_names acc
                      (evaluated_properties_of_schema ~include_unevaluated:true
                         ~depth:(depth - 1) ctx base_uri then_schema instance
                         path)
                | _ -> acc
              else
                match List.assoc_opt "else" schema_pairs with
                | Some else_schema
                  when schema_valid_at ctx base_uri else_schema instance path ->
                    union_names acc
                      (evaluated_properties_of_schema ~include_unevaluated:true
                         ~depth:(depth - 1) ctx base_uri else_schema instance
                         path)
                | _ -> acc)
          | None -> acc
        in
        let annotations =
          [] |> union_names from_refs
          |> union_names property_annotations
          |> union_names pattern_annotations
          |> union_names additional_annotations
          |> collect_schema_map "dependentSchemas"
          |> collect_schema_array "allOf"
          |> collect_schema_array "anyOf"
          |> collect_one_of |> collect_conditionals
        in
        if include_unevaluated then
          match List.assoc_opt "unevaluatedProperties" schema_pairs with
          | Some (`Bool true) ->
              List.fold_left
                (fun acc (name, _) -> add_unique name acc)
                annotations instance_pairs
          | Some (`Assoc _) as unevaluated -> (
              match unevaluated with
              | Some unevaluated_schema ->
                  List.fold_left
                    (fun acc (name, prop_value) ->
                      if List.mem name annotations then acc
                      else if
                        schema_valid_at ctx base_uri unevaluated_schema
                          prop_value
                          (Json_pointer.append path name)
                      then add_unique name acc
                      else acc)
                    annotations instance_pairs
              | _ -> annotations)
          | _ -> annotations
        else annotations
    | _ -> []

let compile_unevaluated_properties_simple : Compiler.keyword_compiler =
  {
    keyword = "unevaluatedProperties";
    compile =
      (fun ctx value ->
        match value with
        | `Bool true -> None
        | `Bool false ->
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    let evaluated =
                      evaluated_properties_of_schema ~include_unevaluated:false
                        ctx ctx.base_uri ctx.schema_obj instance path
                    in
                    List.concat_map
                      (fun (name, _) ->
                        if List.mem name evaluated then []
                        else
                          [
                            Error.make
                              ~instance_path:(Json_pointer.append path name)
                              ~schema_path:ctx.schema_path
                              ~keyword:"unevaluatedProperties"
                              "unevaluated property not allowed";
                          ])
                      pairs
                | _ -> [])
        | _ ->
            let sub_v = ctx.compile_sub value in
            Some
              (fun instance path ->
                match instance with
                | `Assoc pairs ->
                    let evaluated =
                      evaluated_properties_of_schema ~include_unevaluated:false
                        ctx ctx.base_uri ctx.schema_obj instance path
                    in
                    List.concat_map
                      (fun (name, prop_value) ->
                        if List.mem name evaluated then []
                        else sub_v prop_value (Json_pointer.append path name))
                      pairs
                | _ -> []));
  }

let compilers =
  [
    compile_properties;
    compile_pattern_properties;
    compile_additional_properties;
    compile_max_properties;
    compile_min_properties;
    compile_required;
    compile_dependencies;
    compile_property_names;
    compile_dependent_required;
  ]

let draft07_compilers =
  [
    compile_properties;
    compile_pattern_properties;
    compile_additional_properties;
    compile_max_properties;
    compile_min_properties;
    compile_required;
    compile_dependencies;
    compile_property_names;
  ]

let draft04_compilers =
  [
    compile_properties;
    compile_pattern_properties;
    compile_additional_properties;
    compile_max_properties;
    compile_min_properties;
    compile_required;
    compile_dependencies;
  ]

let draft03_compilers =
  [
    compile_draft03_properties;
    compile_pattern_properties;
    compile_additional_properties;
    compile_draft03_dependencies;
  ]

let draft2019_09_compilers =
  [
    compile_properties;
    compile_pattern_properties;
    compile_additional_properties;
    compile_max_properties;
    compile_min_properties;
    compile_required;
    compile_dependencies;
    compile_property_names;
    compile_dependent_required;
    compile_dependent_schemas;
    compile_unevaluated_properties_simple;
  ]

let draft2020_12_compilers =
  [
    compile_properties;
    compile_pattern_properties;
    compile_additional_properties;
    compile_max_properties;
    compile_min_properties;
    compile_required;
    compile_dependencies;
    compile_property_names;
    compile_dependent_required;
    compile_dependent_schemas;
    compile_unevaluated_properties_simple;
  ]
