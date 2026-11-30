open! Base
open Ppxlib

type t =
  { bound_name : label
  ; loc : location
  ; application : applied_name:label * args:module_expr list
  }

val parse_one : structure_item -> (t, loc:Location.t * string) result
