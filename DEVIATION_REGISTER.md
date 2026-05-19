# Deviation Register

This document records intentional product boundaries where this release does
not expose a broader JSON Schema feature as public API.

## No Default Draft API

The package does not expose a top-level validation entrypoint.

Reason: draft selection changes validation behavior. A default draft would hide
that decision from the caller.

Required caller action: choose an explicit module such as
`Jsonschema_validation.Draft2020_12`.

## Format Assertions Are Opt-In

Format validation failures require `~format_assertion:true`.

Reason: JSON Schema draft behavior distinguishes assertion behavior from
annotation behavior for formats.

Required caller action: pass `~format_assertion:true` when invalid format
values should produce validation errors.

## Retriever Media-Type Boundary

Retriever callbacks return already parsed JSON resources. They do not expose
transport metadata such as HTTP `Content-Type`.

Reason: the public retriever type is `Uri.t -> Yojson.Safe.t option`, so the
library cannot inspect response headers or other transport metadata.

Required caller action: when external schema or metaschema resources are
fetched over a transport with media types, enforce the expected JSON Schema
media type in the retriever or caller before returning parsed JSON to the
library.

## JSON Hyper-Schema Is Out Of Scope

The public conformance claim is 100% JSON Schema Core and Validation
conformance for the explicit public draft modules. It does not cover JSON
Hyper-Schema.

Reason: JSON Hyper-Schema is a separate specification, and this package does
not expose a public Hyper-Schema API.

Required caller action: do not use this package as a Hyper-Schema processor.
If Hyper-Schema support is added later, it needs a separate public API,
requirement ledger, evidence gates, and conformance claim.
