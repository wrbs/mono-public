open! Core

type what_to_generate =
  | Intf
  | Impl

module Index : sig
  type t [@@deriving enumerate]
end

module type Generator := sig
  val generate : what_to_generate -> unit
  val test : Index.t list -> unit
end

module Stringlike : Generator
module Bigarray : Generator

module Array : sig
  type t =
    | Array
    | Iarray

  val generate : what_to_generate -> t -> unit
end
