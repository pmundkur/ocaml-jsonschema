let schema_file = ref ""

let json_files = ref []

let add_json_file filename =
  json_files := filename :: !json_files

let usage_msg = Printf.sprintf "Usage: %s <schema> <instance>...\n" Sys.argv.(0)

let cli_arg_list =
  [("-s", Arg.Set_string schema_file, "Schema file")]

module Draft = Jsonschema_validation.Draft2020_12

let json_from_file fln =
  try Yojson.Safe.from_file fln
  with Sys_error err -> (
    Printf.fprintf stderr "Error opening %s %s" fln err;
    exit 1
  )

let () = (
    Arg.parse cli_arg_list add_json_file usage_msg;
    if List.length !json_files == 0 || !schema_file = "" then (
      prerr_string usage_msg;
      exit 0
    );
    let schema = json_from_file !schema_file in
    let instances = List.map (fun fln -> (fln, json_from_file fln)) !json_files in

    let validator = Draft.compile schema in
    List.iter (fun (fln, json) ->
        match Draft.validate validator json with
        | [] ->
           Printf.fprintf stdout "%s is valid.\n" fln
        | errors -> (
          print_endline "%s has errors:";
           List.iter (fun err ->
               Printf.fprintf stdout "%s\n" (Jsonschema_core.Error.to_string err)
             ) errors
        )
      ) instances
  )
