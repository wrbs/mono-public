open! Ppx_helpers.Base_lite
open Ppxlib

val is_unboxed : type_declaration -> bool
val attribute : builder:Builder.t -> attribute
