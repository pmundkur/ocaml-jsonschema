module type Layer = Jsonschema_validation.LAYER

type test_case = { description : string; data : Yojson.Safe.t; valid : bool }

type test_group = {
  group_description : string;
  schema : Yojson.Safe.t;
  tests : test_case list;
}

type file_result = { pass : int; fail : int; errors : string list }

let remotes_dir = "test/suite/remotes"

let resolve_repo_path path =
  let prefixes = [ ""; ".."; "../.."; "../../.."; "../../../.." ] in
  let rec try_prefixes = function
    | [] -> failwith ("path not found: " ^ path)
    | prefix :: tl ->
        let candidate =
          if prefix = "" then path else Filename.concat prefix path
        in
        if Sys.file_exists candidate then candidate else try_prefixes tl
  in
  try_prefixes prefixes

let strip_trailing_hash s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '#' then String.sub s 0 (len - 1) else s

let sort_strings = List.sort String.compare

let rec scan_json_files dir =
  Sys.readdir dir |> Array.to_list |> sort_strings
  |> List.concat_map (fun entry ->
      let path = Filename.concat dir entry in
      if Sys.is_directory path then scan_json_files path
      else if Filename.check_suffix entry ".json" then [ path ]
      else [])

let load_remotes () =
  let remotes_dir = resolve_repo_path remotes_dir in
  let tbl = Hashtbl.create 256 in
  let register uri json = Hashtbl.replace tbl (strip_trailing_hash uri) json in
  List.iter
    (fun path ->
      let rel =
        String.sub path
          (String.length remotes_dir + 1)
          (String.length path - String.length remotes_dir - 1)
      in
      let uri = "http://localhost:1234/" ^ rel in
      register uri (Yojson.Safe.from_file path))
    (scan_json_files remotes_dir);
  let suite_retriever uri =
    Hashtbl.find_opt tbl (strip_trailing_hash (Uri.to_string uri))
  in
  fun uri ->
    match suite_retriever uri with
    | Some json -> Some json
    | None -> Jsonschema_validation.metaschema_retriever uri

let parse_test_file path : test_group list =
  match Yojson.Safe.from_file path with
  | `List groups ->
      List.filter_map
        (function
          | `Assoc pairs ->
              let group_description =
                match List.assoc_opt "description" pairs with
                | Some (`String s) -> s
                | _ -> "unknown"
              in
              let schema =
                match List.assoc_opt "schema" pairs with
                | Some s -> s
                | _ -> `Null
              in
              let tests =
                match List.assoc_opt "tests" pairs with
                | Some (`List ts) ->
                    List.filter_map
                      (function
                        | `Assoc tp ->
                            let description =
                              match List.assoc_opt "description" tp with
                              | Some (`String s) -> s
                              | _ -> ""
                            in
                            let data =
                              match List.assoc_opt "data" tp with
                              | Some v -> v
                              | _ -> `Null
                            in
                            let valid =
                              match List.assoc_opt "valid" tp with
                              | Some (`Bool b) -> b
                              | _ -> true
                            in
                            Some { description; data; valid }
                        | _ -> None)
                      ts
                | _ -> []
              in
              Some { group_description; schema; tests }
          | _ -> None)
        groups
  | _ -> []

let path_segments path =
  let rec aux acc current i =
    if i = String.length path then List.rev (current :: acc)
    else if path.[i] = '/' then aux (current :: acc) "" (i + 1)
    else aux acc (current ^ String.make 1 path.[i]) (i + 1)
  in
  aux [] "" 0 |> List.filter (fun s -> s <> "")

let format_assertion_of_path path =
  let segments = path_segments path in
  match List.rev segments with
  | file :: _ when file = "format-assertion.json" -> true
  | _ ->
      let rec has_format_dir = function
        | [] | [ _ ] -> false
        | "format" :: _ -> true
        | _ :: tl -> has_format_dir tl
      in
      has_format_dir segments

let relative_path ~root path =
  String.sub path
    (String.length root + 1)
    (String.length path - String.length root - 1)

let run_group ~compile ~is_valid group =
  try
    let validator = compile group.schema in
    List.fold_left
      (fun (pass, fail, errors) tc ->
        let actual_valid = is_valid validator tc.data in
        if actual_valid = tc.valid then (pass + 1, fail, errors)
        else
          let error =
            Printf.sprintf "%s / %s: expected %s got %s" group.group_description
              tc.description
              (if tc.valid then "valid" else "invalid")
              (if actual_valid then "valid" else "invalid")
          in
          (pass, fail + 1, error :: errors))
      (0, 0, []) group.tests
  with exn ->
    let test_failures = max 1 (List.length group.tests) in
    let error =
      Printf.sprintf "%s: compile error: %s" group.group_description
        (Printexc.to_string exn)
    in
    (0, test_failures, [ error ])

let run_file ~(compile : Yojson.Safe.t -> Jsonschema_validation.validator)
    ~(is_valid : Jsonschema_validation.validator -> Yojson.Safe.t -> bool) path
    =
  let groups = parse_test_file path in
  List.fold_left
    (fun acc group ->
      let pass, fail, errors = run_group ~compile ~is_valid group in
      {
        pass = acc.pass + pass;
        fail = acc.fail + fail;
        errors = List.rev_append errors acc.errors;
      })
    { pass = 0; fail = 0; errors = [] }
    groups

let compile_for_path (module Layer : Layer) retriever path schema =
  let format_assertion = format_assertion_of_path path in
  Layer.compile ~format_assertion ~retriever schema

let suite_cases name suite_dir (module Layer : Layer) =
  let suite_dir = resolve_repo_path suite_dir in
  let retriever = load_remotes () in
  scan_json_files suite_dir
  |> List.map (fun path ->
      let rel = relative_path ~root:suite_dir path in
      Alcotest.test_case rel `Quick (fun () ->
          let result =
            run_file
              ~compile:(compile_for_path (module Layer) retriever path)
              ~is_valid:Layer.is_valid path
          in
          if result.fail > 0 then
            Alcotest.failf "%s: %d pass, %d fail\n%s" rel result.pass
              result.fail
              (String.concat "\n" (List.rev result.errors))))
  |> fun cases -> Alcotest.run name [ ("files", cases) ]
