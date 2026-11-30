open Core

(** [S] is right now the same as [One_format.S]. It's nominally distinct since when we
    have more than one sexp or binio format, [S] (unlike [One_format.S]) should contain
    them all. *)
module type%template S = sig @@ p
  type t [@@deriving bin_io, sexp]
end
[@@modality p = (portable, nonportable)]

module type All_formats = sig @@ portable
  module type%template S = S [@modality p] [@@modality p = (portable, nonportable)]

  type 'a t : value mod contended

  val stable
    :  (module Binable_and_sexpable.S with type t = 'a)
    -> (module S with type t = 'a)

  val%template wrap : ((module S with type t = 'a)[@mode p]) -> 'a t @ p
  [@@mode p = (portable, nonportable)]

  val%template unwrap : 'a t @ p -> ((module S with type t = 'a)[@mode p])
  [@@mode p = (portable, nonportable)]
end
