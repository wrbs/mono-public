open! Core
open! Hardcaml

module Request : sig
  type 'a t =
    { enable : 'a
    ; addr : 'a
    ; write : 'a
    ; data : 'a
    }
  [@@deriving hardcaml]
end

module Response : sig
  type 'a t =
    { data : 'a [@bits 16]
    ; ready : 'a
    }
  [@@deriving hardcaml]
end

module Mapping : sig
  type t

  val dual_port_ram
    :  ?clock_b:Signal.t
    -> ?clear_b:Signal.t
    -> port_b:Signal.t Hardcaml_xilinx.Ram_port.t
    -> name:string
    -> size:int
    -> unit
    -> t * Signal.t

  val ram : name:string -> size:int -> t
  val extend_mirroring : t -> to_bits:int -> t
  val concat : t -> t -> t

  module O : sig
    val ( <|< ) : t -> t -> t
  end

  val build
    :  ?build_mode:Build_mode.t (** default: simulation if flattened design *)
    -> t
    -> Scope.t
    -> clocking:Signal.t Clocking.t
    -> request:Signal.t Request.t
    -> Signal.t Response.t
end
