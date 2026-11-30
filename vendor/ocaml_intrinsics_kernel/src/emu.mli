@@ portable

module type S = sig @@ portable
  type t : immutable_data

  val count_leading_zeros : t @ local -> t
  val count_set_bits : t @ local -> t
  val count_trailing_zeros : t @ local -> t
  val shift_left : t @ local -> t @ local -> t @ local
  val shift_right : t @ local -> t @ local -> t @ local
  val shift_right_logical : t @ local -> t @ local -> t @ local
end

module Int : S with type t := int
module Int32 : S with type t := int32
module Int64 : S with type t := int64
module Nativeint : S with type t := nativeint

(* For use in [Ox] with [int8] and [int16] *)
module type Intlike = sig @@ portable
  type t : immutable_data

  val logand : t @ local -> t @ local -> t @ local
  val zero : t
  val one : t
  val equal : t @ local -> t @ local -> bool
  val compare : t @ local -> t @ local -> int
  val shift_right : t @ local -> int -> t @ local
  val shift_right_logical : t @ local -> int -> t @ local
  val shift_left : t @ local -> int -> t @ local
  val bitwidth : t
  val to_int : t @ local -> int
  val of_int : int -> t
end

module Make : functor (I : Intlike) -> S with type t = I.t
