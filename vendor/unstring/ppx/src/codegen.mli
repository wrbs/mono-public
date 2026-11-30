open! Base
open! Ppxlib

(** This module defines the code generation for unstring and restring, given the
    intermediate representation *)

module Unstring : sig
  (** [binding_name type_name] is the name of the generated unstring function for the type
      called [type_name], e.g. [binding_name "foo" = "unstring_foo"] (with ["t"] mapping
      to just ["unstring"]). *)
  val binding_name : string -> string

  (** Generates the unstring expression for an IR tree.

      [type_params] maps type variable names (without the leading ['], e.g. ["a"] for
      ['a]) to the names of the variables holding the unstring functions for those type
      parameters. The caller is responsible for binding those variables (e.g. as function
      parameters of the generated binding); [of_ir] just references them wherever a type
      variable occurs. Pass an empty map for types with no type parameters. *)
  val of_ir : type_params:(string, string, _) Map.t -> expression Ir.t loc -> expression
end

module Restring : sig
  (** [binding_name type_name] is the name of the generated restring function for the type
      called [type_name], e.g. [binding_name "foo" = "restring_foo"] (with ["t"] mapping
      to just ["restring"]). *)
  val binding_name : string -> string

  (** Generates the restring expression for an IR tree. [type_params] is as in
      {!Unstring.of_ir}, except the variables hold restring functions. *)
  val of_ir : type_params:(string, string, _) Map.t -> expression Ir.t loc -> expression
end
