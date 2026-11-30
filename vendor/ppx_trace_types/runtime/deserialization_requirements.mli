@@ portable

open! Core

(** The user (via [Serializer.all]) is allowed to specify multiple deserialization
    requirements. The [for_all_deserializers] requirement will be checked for all
    deserializers, while the [for_current_deserializers] will be checked on "current"
    deserializers.

    The meaning of "current deserializers" depends on whether a compile-time check or a
    deploy-time check is being performed. For the deploy-time check, it's the executable
    being deployed. For the compile-time check, it's every executable compiled in the
    repo. *)
type t =
  { for_all_deserializers : Deserialization_requirement.t
  ; for_current_deserializers : Deserialization_requirement.t
  }
[@@deriving compare ~localize, hash, sexp_of]

module Stable : sig
  module V1 : sig
    type nonrec t = t [@@deriving bin_io, compare ~localize, sexp]
  end
end
