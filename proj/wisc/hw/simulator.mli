open! Core
open! Hardcaml
open! Wisc

module Sim : sig
  type t = (Bits.t ref System.I.t, Bits.t ref System.O.t) Cyclesim.t
end

type t

val create
  :  ?config:Cyclesim.Config.t
  -> ?wrap:(Sim.t -> Sim.t)
  -> ?cycles_per_byte:int
  -> unit
  -> t

val advance : t -> cycles:int -> unit
val run_command : ?max_cycles:int -> t -> 'a Driver.Control_command.t -> 'a

include Driver.Control_functions.S with type t := t and type 'a res := 'a
