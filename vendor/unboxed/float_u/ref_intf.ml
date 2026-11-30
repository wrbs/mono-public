open! Core

module type T = sig
  type elt : float64
  type t

  val create : elt -> t
  val create_local : elt -> t @ local [@@zero_alloc]
  val create_zero : unit -> t
  val get : t @ local -> elt [@@zero_alloc]
  val set : t @ local -> elt -> unit [@@zero_alloc]
  val add : t @ local -> elt -> unit [@@zero_alloc]

  module O : sig
    val ref : elt -> t @ local [@@zero_alloc]
    val ( ! ) : t @ local -> elt [@@zero_alloc]
    val ( := ) : t @ local -> elt -> unit [@@zero_alloc]
    val ( += ) : t @ local -> elt -> unit [@@zero_alloc]
  end
end
