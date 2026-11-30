open! Core

(** [One_format] is the same as [Binable_sexpable.S], except it comes with a convenient
    type [t] that interacts better with the mode system than first-class modules. *)

module type%template [@modality p = (portable, nonportable)] S = sig @@ p
  include Binable_and_sexpable.S
end

module type%template [@modality p = (portable, nonportable)] S1 = sig @@ p
  include Binable_and_sexpable.S1
end

module type%template [@modality p = (portable, nonportable)] S2 = sig @@ p
  include Binable_and_sexpable.S2
end

module type%template [@modality p = (portable, nonportable)] S3 = sig @@ p
  type ('a, 'b, 'c) t [@@deriving bin_io, sexp]
end

module type One_format = sig @@ portable
  type 'a t : value mod contended

  [%%template:
  [@@@modality.default p = (portable, nonportable)]

  module type S = S [@modality p]
  module type S1 = S1 [@modality p]
  module type S2 = S2 [@modality p]
  module type S3 = S3 [@modality p]]

  (** This takes [(module S)[@mode p]] which is different from [(module S) @ p]. It takes
      a first class module where all functions are portable (possible to construct),
      instead of a portable first class module (impossible to construct today). When the
      compiler supports the latter, this module ceases to be useful. *)
  val%template wrap : ((module S with type t = 'a)[@mode p]) -> 'a t @ p
  [@@mode p = (portable, nonportable)]

  val%template unwrap : 'a t @ p -> ((module S with type t = 'a)[@mode p])
  [@@mode p = (portable, nonportable)]
end
