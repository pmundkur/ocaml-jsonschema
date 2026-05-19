(** Schema registry — stores and resolves schemas by URI.

    Handles $id registration, $ref resolution, base URI tracking, and circular
    reference detection via the placeholder pattern. *)

type t
(** The registry. Mutable during schema indexing/compilation. *)

type validator = Yojson.Safe.t -> Json_pointer.t -> Error.t list
(** A compiled validator: instance -> instance_path -> errors. *)

type retriever = Uri.t -> Yojson.Safe.t option
(** Optional retriever for loading external schemas by URI. The retriever
    returns already parsed JSON resources; transport metadata such as HTTP
    Content-Type is outside this API and must be enforced by the caller or
    retriever before returning a value. *)

type schema_dialect
(** Draft-specific schema indexing profile. *)

type schema_dialect_selector = schema_dialect -> Yojson.Safe.t -> schema_dialect
(** Select the schema indexing profile for a schema resource. The current
    profile is passed in so unknown [$schema] URIs can keep the surrounding
    dialect. *)

type schema_resource = {
  path : Json_pointer.t;
  schema_uri : string;
  schema : Yojson.Safe.t;
}

val draft03_schema_dialect : schema_dialect
(** Draft-03 schema indexing profile: [id] identifiers and Draft-03 schema
    container keywords. *)

val draft04_schema_dialect : schema_dialect
(** Draft-04 schema indexing profile: [id] identifiers and Draft-04 schema
    container keywords. *)

val draft06_schema_dialect : schema_dialect
(** Draft-06 schema indexing profile: [$id] identifiers and Draft-06 schema
    container keywords. *)

val draft07_schema_dialect : schema_dialect
(** Draft-07 schema indexing profile: [$id] identifiers and Draft-07 schema
    container keywords. *)

val draft2019_09_schema_dialect : schema_dialect
(** Draft 2019-09 schema indexing profile: [$id] identifiers, [$anchor] named
    fragments, [$defs], and Draft 2019-09 schema container keywords. *)

val draft2020_12_schema_dialect : schema_dialect
(** Draft 2020-12 schema indexing profile: [$id] identifiers, [$anchor] and
    [$dynamicAnchor] named fragments, [$defs], [prefixItems], and Draft 2020-12
    schema container keywords. *)

val standard_schema_dialect_selector : schema_dialect_selector
(** Select a known JSON Schema draft indexing profile from a schema resource's
    [$schema] URI. Unknown URIs keep the current profile. *)

val validate_schema_keywords :
  schema_dialect:schema_dialect ->
  schema_dialect_selector:schema_dialect_selector ->
  Yojson.Safe.t ->
  Error.t list
(** Validate Core [$schema] keyword placement and URI shape using the same
    draft-specific schema-container traversal rules as registry indexing. This
    checks schema-document validity, not JSON instance validity. *)

val schema_resources_with_schema_uri :
  schema_dialect:schema_dialect ->
  schema_dialect_selector:schema_dialect_selector ->
  Yojson.Safe.t ->
  schema_resource list
(** Return schema resources that declare a string [$schema], using the same
    resource-boundary and draft-specific traversal rules as schema indexing. *)

val create :
  ?schema_dialect:schema_dialect ->
  ?schema_dialect_selector:schema_dialect_selector ->
  ?retriever:retriever ->
  unit ->
  t
(** Create an empty registry with an optional retriever for remote schemas. *)

val add : t -> Uri.t -> Yojson.Safe.t -> unit
(** Add a raw schema to the registry at the given URI. Also scans the schema for
    $id keywords and registers sub-schemas. *)

val resolve_raw : t -> Uri.t -> Yojson.Safe.t option
(** Resolve a URI to its raw JSON schema. Tries the registry first, then the
    retriever if one was provided. Returns [None] if not found. *)

val resolve_with_base : t -> Uri.t -> (Yojson.Safe.t * Uri.t) option
(** Resolve a URI and return both the schema and its effective base URI
    (accounting for $id keywords along the JSON Pointer path). *)

val resolve_with_base_and_path :
  t -> Uri.t -> (Yojson.Safe.t * Uri.t * Json_pointer.t) option
(** Resolve a URI and also return the schema JSON Pointer location inside the
    root schema document. Named anchors and dynamic anchors return the pointer
    where the anchor was declared. JSON Pointer fragments return that pointer
    directly. *)

val dynamic_anchors_for_resource : t -> Uri.t -> (string * Uri.t) list
(** Dynamic anchors declared by the schema resource identified by the given base
    URI. Nested schemas that introduce a new $id belong to their own resource
    and are not returned for the parent resource. *)

val is_dynamic_anchor_uri : t -> Uri.t -> bool
(** Whether the exact URI names a [$dynamicAnchor], rather than a plain
    [$anchor] with the same fragment. *)

val set_compiled : t -> Uri.t -> validator -> unit
(** Store a compiled validator at the given URI. *)

val get_compiled : t -> Uri.t -> validator option
(** Get a compiled validator, if available. *)

val is_compiling : t -> Uri.t -> bool
(** Check if a URI is currently being compiled (cycle detection). *)

val mark_compiling : t -> Uri.t -> unit
(** Mark a URI as currently being compiled. *)

val on_compiled : t -> Uri.t -> (validator -> unit) -> unit
(** Register a callback to be called when a cyclic ref's compilation completes.
    The callback receives the final validator. *)
