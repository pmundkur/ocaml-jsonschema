open Jsonschema_validation

module type Layer = Jsonschema_validation.LAYER

let j = Yojson.Safe.from_string
let schema = j {|{"type":"string"}|}

let assert_type_string_contract name (module Layer : Layer) =
  let validator = Layer.compile schema in
  Alcotest.(check bool)
    (name ^ " accepts string") true
    (Layer.is_valid validator (`String "ok"));
  Alcotest.(check bool)
    (name ^ " rejects int") false
    (Layer.is_valid validator (`Int 1))

let implemented_cases : (string * (module Layer)) list =
  [
    ("Draft03", (module Draft03));
    ("Draft04", (module Draft04));
    ("Draft06", (module Draft06));
    ("Draft07", (module Draft07));
    ("Draft2019_09", (module Draft2019_09));
    ("Draft2020_12", (module Draft2020_12));
  ]

let () =
  Alcotest.run "draft-layers"
    [
      ( "layers",
        List.map
          (fun (name, layer) ->
            Alcotest.test_case name `Quick (fun () ->
                assert_type_string_contract name layer))
          implemented_cases );
    ]
