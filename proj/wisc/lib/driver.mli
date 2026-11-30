open! Core
open! Ints

module Trace : sig
  type t =
    { pc : U16.t
    ; r1 : U16.t
    ; r2 : U16.t
    ; r3 : U16.t
    ; r4 : U16.t
    ; r5 : U16.t
    ; r6 : U16.t
    ; r7 : U16.t
    ; r8 : U16.t
    ; r9 : U16.t
    ; ra : U16.t
    ; rb : U16.t
    ; rc : U16.t
    ; rd : U16.t
    ; re : U16.t
    }
  [@@deriving sexp_of]
end

module Control_command : sig
  type _ t =
    | Reset : unit t
    | Write :
        { addr : U16.t
        ; len : U16.t
        ; get : int -> U16.t
        }
        -> unit t
    | Dump :
        { addr : U16.t
        ; len : U16.t
        }
        -> U16.t array t
    | Run : unit t
    | Break : unit t
    | Step : unit t
    | Trace : Trace.t t
end

module Control_functions : sig
  module type S = sig
    type t
    type 'a res

    val reset : t -> unit res
    val write' : t -> addr:U16.t -> len:U16.t -> get:(int -> U16.t) -> unit res
    val write : t -> addr:U16.t -> data:U16.t iarray -> unit res
    val dump : t -> addr:U16.t -> len:U16.t -> U16.t array res
    val run : t -> unit res
    val break : t -> unit res
    val step : t -> unit res
    val trace : t -> Trace.t res
  end

  module Make (I : sig
      type t
      type 'a res

      val send_command : t -> 'a Control_command.t -> 'a res
    end) : S with type t := I.t and type 'a res := 'a I.res
end

type t

val create : emit:(char -> unit) -> on_log:(U16.t -> unit) -> t
val send_command : t -> 'a Control_command.t -> f:('a -> unit) -> unit
val handle_char : t -> char -> unit

include Control_functions.S with type t := t and type 'a res := f:('a -> unit) -> unit
