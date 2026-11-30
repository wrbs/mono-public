@@ portable

open! Core

(** This is an argument to [Serializer.all]. See that function's documentation for more
    information. *)
type t =
  | All_must_be_deserialized
  | At_least_one_must_be_deserialized
  | No_requirement
[@@deriving compare ~localize, sexp_of]

module Stable : sig
  module V1 : sig
    type nonrec t = t [@@deriving bin_io, compare ~localize, hash, sexp]
  end
end
