open! Base
open! Ppxlib

(** This module defines the types comprising the intermediate representation between the
    raw AST the ppx runs on, and the resulting generated values (unstring, restring) *)

(** Keys holes inside formats; [Number _] corresponds to numbered holes like ["%{3}"],
    [Label _] corresponds to labelled holes like ["%{some_label}"] *)
module Hole_key : sig
  type t =
    | Number of int
    | Label of string
  [@@deriving sexp_of, compare ~localize]

  include Comparator.S with type t := t

  val to_string : t -> string
  val to_string_hum : t -> total_count:int -> string
  val label : t -> string option
end

(** A parsed format. Usually this comes from a format-valued attribute such as [@format],
    [@none], [@repeated], or [@unit], but code may also synthesize identity formats while
    lowering AST into this IR. *)
module Format : sig
  module Segment : sig
    type 'hole t =
      | Pattern of Unstring_from_re.Model.t
      | Hole of 'hole
      | Embed of expression
  end

  type 'hole t = 'hole Segment.t list loc

  (** Raises an error if the holes in the format don't match the provided fields *)
  val substitute : Hole_key.t t -> fields:(Hole_key.t * 'a) list -> 'a t
end

module Repeated : sig
  type t =
    { lower : int option
    ; upper : int option
    ; sep : Hole_key.t Format.t
    }
end

(** Attributes attached to a type-constructor occurrence, e.g. [@none], [@repeated],
    [@pattern], [@unit], and [@char]. The [@format] attribute is represented as a [Format]
    node wrapping the corresponding type node. *)
module Type_attrs : sig
  type t =
    { none : Hole_key.t Format.t option
    ; repeated : Repeated.t option
    ; pattern : Hole_key.t Format.t option
    ; unit : Hole_key.t Format.t option
    ; char : expression option
    }

  val empty : t
end

module Wrapper : sig
  type t =
    { join_method : [ `Record | `Tuple ]
    ; constructor : [ `None | `Variant of string | `Poly_variant of string ]
    }

  (** Invariants:

      - [`Tuple] uses field cardinality to determine the payload shape: zero fields is
        unit/nullary, one field is identity/unary, and multiple fields are a tuple.
      - [`Record] requires all field keys to be labels and constructs a record payload.
      - [`Record] with [`Poly_variant _] is invalid; polymorphic variants have tuple-style
        payloads. *)
end

(** A parsed, simplified representation of what the ppx extracts from an AST node. Client
    code should match on that to produce the full Unstring.t correspondingly. *)
type 'a t =
  | Format of
      { fields : (Hole_key.t * 'a t loc) list
      ; format : Hole_key.t Format.t
      ; wrapper : Wrapper.t
      }
  | Variant of 'a t loc list
  | Type of
      { name : Longident.t
      ; attrs : Type_attrs.t
      ; args : 'a t loc list
      }
  | Stringable of
      { name : Longident.t
      ; pattern : Hole_key.t Format.t
      }
  | Type_var of string
  | Inherit of
      { type_ : core_type
      ; value : 'a t loc
      }
  | Custom of 'a
