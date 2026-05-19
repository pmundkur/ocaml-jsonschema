(** Regex engine - ECMAScript backend.

    JSON Schema patterns use ECMAScript regular-expression syntax and are not
    implicitly anchored. Keep the backend behind this module boundary so
    validation keywords do not depend on engine-specific APIs. *)

type t = Ecma_regex.t

let json_schema_flags = Ecma_regex.flags ~unicode:true ()

let compile pattern =
  match Ecma_regex.compile ~flags:json_schema_flags pattern with
  | Ok re -> Ok re
  | Error msg -> Error ("invalid regex: " ^ pattern ^ ": " ^ msg)

let matches re s = Ecma_regex.search re s
