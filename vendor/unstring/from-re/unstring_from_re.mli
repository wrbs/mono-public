open! Base

(** This module defines a translation for a [Re.t] into a model that the [Unstring.t]
    would later be built from. *)

module Model : sig
  type t =
    | Sequence of t list
    | Alternative of t list
    | Repeat of (t * lower:int * upper:int option)
    | Char of Char_set.t
    | Literal of string
  [@@deriving sexp_of]
end

(** Converts [Re.t] into [Model.t], returning an error if any operation is unsupported.
    The conversion preserves semantics; more concretely, if one builds a [unit Unstring.t]
    from the [Model.t] in the straightforward way, the result matches a string iff the
    original [Re.t] matched that whole string if anchored. *)
val of_re_t : Re.t -> Model.t Or_error.t
