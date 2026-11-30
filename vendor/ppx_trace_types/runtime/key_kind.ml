open! Core

type kind =
  | Variant of { argument_is_inline_record : bool }
  | Not_a_variant

type t =
  { kind : kind
  ; sort_key : float
  }
