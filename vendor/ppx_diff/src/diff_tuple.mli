open! Ppx_helpers.Base_lite

val create
  :  How_to_diff.t Type_kind.tuple_element list
  -> builder:Builder.t
  -> create_core:Core_diff.Create.t
  -> Core_diff.t

val create_inlined
  :  How_to_diff.t Type_kind.core list
  -> builder:Builder.t
  -> create_core:Core_diff.Create.t
  -> Core_diff.t
