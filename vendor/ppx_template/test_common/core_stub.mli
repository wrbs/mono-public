open! Stdppx
open Basement.Primitives

module Subatomic : sig
  type 'a t = 'a Basement.Subatomic.t

  val get : 'a t -> 'a
  val incr : int t -> unit
  val incr__sync : int t @ shared -> unit
  val decr : int t -> unit
  val decr__sync : int t @ shared -> unit
end

module Array : sig
  type 'a t = 'a array

  val init : int -> f:(int -> 'a) -> 'a t
  val append : 'a t -> 'a t -> 'a t
  val length : 'a t @ contended -> int
  val get : 'a t -> int -> 'a
  val get__shared : 'a t @ shared -> int -> 'a @ shared
end

module Float_u : sig
  type t = float#

  val of_float : float -> t
  val to_float : t -> float
  val neg : t -> t
  val ( - ) : t -> t -> t
end

module Int32_u : sig
  type t = Int32_u.t

  val of_int32 : int32 -> t
  val to_int32 : t -> int32
  val to_float : t -> float
end

module Int64_u : sig
  type t = Int64_u.t

  val of_int64 : int64 -> t
  val to_int64 : t -> int64
  val to_float : t -> Float_u.t
end

module Bool : sig
  external select
    :  bool
    -> ('a[@local_opt])
    -> ('a[@local_opt])
    -> ('a[@local_opt])
    = "caml_csel_value"
end

val print_s : Sexp.t -> unit

module Fn : sig
  val id : 'a -> 'a
end

module Generate : sig
  val float : unit -> float
  val int32 : unit -> int32
  val int64 : unit -> int64
  val tuple : (unit -> 'a) -> (unit -> 'b) -> unit -> 'a * 'b
  val list : (unit -> 'a) -> 'a list
end
