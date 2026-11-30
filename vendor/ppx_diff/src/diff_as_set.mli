open! Ppx_helpers.Base_lite
open Ppxlib

val create
  :  How_to_diff.t Type_kind.core_kind
  -> elt:core_type option
  -> context:Context.t
  -> Core_diff.t
