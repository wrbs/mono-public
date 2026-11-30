open! Core

(** This type is just a bit of extra information used to help the sexp serializer produce
    sexps that are the same as normal sexps. It has no purpose besides sexp formatting. *)
type kind =
  | Variant of { argument_is_inline_record : bool }
  | Not_a_variant
  (** Represents either a record field, or just a key constructed by hand. *)

type t =
  { kind : kind
  ; sort_key : float
  }
