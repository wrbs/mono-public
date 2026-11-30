@@ portable

open Core

(** This module represents some a unique identifier for a type constructor. Right now, we
    always use the bin digest, although you could imagine it being something else in the
    future. *)

type t : value mod contended portable [@@deriving compare ~localize, hash, sexp_of]

val of_binable : (module Binable.S) -> Source_code_position.t -> t

module type Binable1 = sig
  type 'a t

  include Binable.S1 with type 'a t := 'a t
end

val of_binable1 : (module Binable1) -> Source_code_position.t -> t

module type Binable2 = sig
  type ('a, 'b) t

  include Binable.S2 with type ('a, 'b) t := ('a, 'b) t
end

val of_binable2 : (module Binable2) -> Source_code_position.t -> t

module type Binable3 = sig
  type ('a, 'b, 'c) t

  include Binable.S3 with type ('a, 'b, 'c) t := ('a, 'b, 'c) t
end

val of_binable3 : (module Binable3) -> Source_code_position.t -> t

module Stable : sig
  module V1 : sig
    type nonrec t = t [@@deriving bin_io, compare ~localize, sexp]
  end
end
