open! Base
open! Import

(** This module is meant to abstract out all the little differences between serializers
    and deserializers. For example, [Serializer] has a [lift] function while
    [Deserializer] has a [map] function, etc. *)
type t =
  | Serializer
  | Deserializer

(** [canonical_name_*] functions refer to the name of the actual values produced by the
    ppx (analogous to [foo_of_sexp], etc., for the sexp preprocessor).

    [canonical_name_def] is the pattern used to define the value, while
    [canonical_name_use] is the expression used to use the value.

    [canonical_name_sig] gives a signature item binding the value generated from the given
    type declaration. *)
val canonical_name : t -> type_name:string -> string

val canonical_name_def : t -> type_name:string -> loc:location -> pattern
val canonical_name_use : t -> type_name:longident_loc -> mode:Mode_attr.t -> expression
val canonical_name_sig : t -> type_declaration -> portable:bool -> signature_item
val stable : t -> loc:location -> mode:Mode_attr.t -> expression

(** [tick_a_type] should be a type where the one parameter is a ['a] (or a [Ptyp_var "a"]
    if you're writing out the AST manually). *)
val stable_with_one_parameter
  :  t
  -> tick_a_type:core_type
  -> loc:location
  -> mode:Mode_attr.t
  -> portable:bool
  -> expression * preamble:structure

val stable_with_two_parameters
  :  t
  -> tick_a_tick_b_type:core_type
  -> loc:location
  -> mode:Mode_attr.t
  -> portable:bool
  -> expression * preamble:structure

(** [tick_a_tick_b_tick_c_type] should be a type where the three parameters are ['a],
    ['b], and ['c] in that order. *)
val stable_with_three_parameters
  :  t
  -> tick_a_tick_b_tick_c_type:core_type
  -> loc:location
  -> mode:Mode_attr.t
  -> portable:bool
  -> expression * preamble:structure
