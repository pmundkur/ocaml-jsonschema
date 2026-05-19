(** JSON Schema validation and result output.

    Compiles JSON Schema documents into validators and validates JSON instances
    against them through explicit draft-specific modules. Result APIs expose
    structured errors, annotations, and output JSON projections. *)

type validator = Jsonschema_core.Registry.validator
(** Re-export core types. *)

type error = Jsonschema_core.Error.t
type output_format = Flag | Basic | Detailed | Verbose

type annotation = {
  keyword : string;
  value : Yojson.Safe.t;
  instance_location : Jsonschema_core.Json_pointer.t;
  schema_location : Jsonschema_core.Json_pointer.t;
  keyword_location : Jsonschema_core.Json_pointer.t;
  absolute_keyword_location : Uri.t option;
}

type output_unit = {
  valid : bool;
  keyword_location : Jsonschema_core.Json_pointer.t;
  absolute_keyword_location : Uri.t option;
  instance_location : Jsonschema_core.Json_pointer.t;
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

type evaluator

(** Retriever boundary: retrievers return already parsed JSON resources. The
    validation API does not receive transport metadata such as HTTP
    Content-Type, so media-type policy for remotely fetched resources is the
    caller/retriever responsibility. *)

val metaschema_retriever :
  ?retriever:(Uri.t -> Yojson.Safe.t option) -> Uri.t -> Yojson.Safe.t option
(** Resolve bundled official JSON Schema metaschemas before falling back to an
    optional caller retriever. This covers the public draft metaschema URIs and
    the 2019-09/2020-12 vocabulary metaschema resources bundled with the
    library. *)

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
  (** Validate schema-document requirements handled locally by the selected
      draft layer. This is separate from validating JSON instances against a
      compiled schema. *)

  val is_valid_schema :
    ?base_uri:Uri.t ->
    ?retriever:(Uri.t -> Yojson.Safe.t option) ->
    Yojson.Safe.t ->
    bool
end

module Draft03 : LAYER
(** Explicit JSON Schema draft layers. *)

module Draft04 : LAYER
module Draft06 : LAYER
module Draft07 : LAYER
module Draft2019_09 : LAYER
module Draft2020_12 : LAYER
