@@ portable

(** The kind of an RPC

    Unlike [Rpc_shapes.Just_digests], there is no [Unknown] constructor: every
    implementation knows its kind statically, so any menu that carries kinds carries them
    for all of its entries. We represent the absence of kind at the [Menu.t] level. *)

open! Core

type t =
  | Rpc
  | One_way
  | Streaming_rpc
[@@deriving equal ~localize, globalize, sexp_of, variants]

val of_just_digests : Rpc_shapes.Just_digests.t -> t or_null

module Stable : sig
  module V1 : sig
    type nonrec t = t =
      | Rpc
      | One_way
      | Streaming_rpc
    [@@deriving
      bin_io ~localize
      , compare ~localize
      , equal ~localize
      , globalize
      , hash
      , sexp
      , stable_witness]
  end
end
