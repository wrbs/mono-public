open! Import
include Common.Extension

val deepen : loc:location -> Instance.t -> expression -> unboxed_access list -> expression
