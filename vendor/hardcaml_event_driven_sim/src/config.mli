open! Core

module Sim_mode : sig
  type t =
    | Evsim
    | Hybrid of Hybrid_sim_options.t

  val default_hybrid : t
  val all : t list
end

type t =
  { is_internal_port : (Hardcaml.Signal.t -> bool) option
  ; sim_mode : Sim_mode.t
  ; combine_wires : bool
  ; register_start_at : Start_at.t
  ; memory_start_at : Start_at.t
  }

val default : t
val trace_all : t
