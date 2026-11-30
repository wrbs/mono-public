open! Core
open! Hardcaml
open Wisc

module Registers : sig
  type 'a t =
    { r1 : 'a [@bits 16]
    ; r2 : 'a [@bitrs 16]
    ; r3 : 'a [@bits 16]
    ; r4 : 'a [@bits 16]
    ; r5 : 'a [@bits 16]
    ; r6 : 'a [@bits 16]
    ; r7 : 'a [@bits 16]
    ; r8 : 'a [@bits 16]
    ; r9 : 'a [@bits 16]
    ; ra : 'a [@bits 16]
    ; rb : 'a [@bits 16]
    ; rc : 'a [@bits 16]
    ; rd : 'a [@bits 16]
    ; re : 'a [@bits 16]
    }
  [@@deriving hardcaml]

  val get : 'a t -> [< Register.real ] -> 'a
end

module I : sig
  type 'a t =
    { clocking : 'a Clocking.t
    ; response : 'a Mem.Response.t
    ; init_pc : 'a [@bits 16]
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t =
    { request : 'a Mem.Request.t
    ; pc : 'a
    ; registers : 'a Registers.t
    ; at_instr_start : 'a
    }
  [@@deriving hardcaml]
end

val create : Scope.t -> Signal.t I.t -> Signal.t O.t
val hierachichal : ?instance:string -> Scope.t -> Signal.t I.t -> Signal.t O.t
