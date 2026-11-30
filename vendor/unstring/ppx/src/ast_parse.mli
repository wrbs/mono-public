open! Base
open! Ppxlib

(** This module defines how to parse the AST into the ppx_unstring IR.

    The [custom] arg defines how to read the "custom" attribute from a type. *)

val of_type : core_type -> custom:(core_type -> 'a option) -> 'a Ir.t loc

val of_decl
  :  type_declaration
  -> custom:(core_type -> 'a option)
  -> 'a Ir.t loc * type_vars:string list

val of_expression : expression -> custom:(core_type -> 'a option) -> 'a Ir.t loc
