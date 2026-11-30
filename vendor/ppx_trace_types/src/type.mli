open! Base
open! Import

module Field : sig
  type 'type_ t =
    { type_ : 'type_
    ; name : string
    ; loc : location
    ; ocaml_name : string
    ; id : int
    ; sort_key : expression
    ; overrides : Overrides.t
    ; unwrap_option : bool
    (** See [stable_type.mli] for the meaning of "unwrap_option". *)
    }
end

module Constructor : sig
  type 'type_ t =
    { type_ : 'type_ option
    ; name : string
    ; ocaml_name : string
    ; id : int
    ; sort_key : expression
    ; loc : location
    ; overrides : Overrides.t
    ; argument_is_inline_record : bool
    }
end

(** Although this type is fully recursive, you can't actually express that full degree of
    recursion in ocaml. But it doesn't hurt, and we need some degree of recursion for
    polymorphic variants and inline records. *)
type without_args' =
  | Stable of core_type
  | Record of
      { fields : without_args Field.t list
      ; inline : bool
      }
  | Variant of
      { constructors : without_args Constructor.t list
      ; polymorphic : bool
      }

and without_args = without_args' Located.t

type t =
  { without_args : without_args
  ; args : pattern list
  ; mode : Mode_attr.t
  (** The mode attribute to used to select the instance of templated
      deserializers/serializers. When [portable = true], then [mode] is the variable [p].
      This lets us be flexible when generating serializer/deserializer functions for
      parameterized types. (The generated deserializer/serializer functions are templated
      over whether the type parameter's serializers/deserializers is portable, which
      allows for the functions to be used in both portable and nonportable contexts.) *)
  ; portable : bool
  (** Whether [~portable] was specified on the trace-types declaration. *)
  }

val of_type_decl
  :  type_declaration
  -> default_id_generation:Default_id_generation.t
  -> mode:Mode_attr.t
  -> portable:bool
  -> t

val conversion
  :  t
  -> which_conversion:Which_conversion.t
  -> expression * preamble:structure
