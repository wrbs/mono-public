@@ portable

open Core

(** A [t] is something that can be looked up in (the first level of) a dictionary. If the
    dictionary came from a sexp representation, the [name] will be used, otherwise the
    [id] will be used.

    Some keys are reserved for potential future expansion of the library. The [private]
    annotation is to ensure that [id] and [name] are either both internal or both
    user-facing. *)
type t = private
  { id : int
  ; name : string
  }
[@@deriving compare ~localize, hash, sexp_of]

val create_exn : ?id:int -> name:string -> unit -> t
val create_internal_exn : ?id:int -> name:string -> unit -> t

module Stable : sig
  module V1 : sig
    type nonrec t = t [@@deriving bin_io, compare ~localize, hash, sexp]
  end
end
