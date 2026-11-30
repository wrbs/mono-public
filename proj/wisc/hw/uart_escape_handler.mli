open! Core
open! Hardcaml
open! Wisc

module I : sig
  type 'a t =
    { clocking : 'a Clocking.t
    ; from_host_raw : 'a Uart.t
    ; to_host : 'a Uart.t
    ; escape_output : 'a
    ; multi_byte_message : 'a
    (** from a [to_host] byte sent while high until it goes low, logs are marked *)
    ; log : 'a With_valid.t
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t =
    { clear' : 'a
    ; from_host : 'a Uart.t
    ; to_host_raw : 'a Uart.t
    ; log_ready : 'a
    }
  [@@deriving hardcaml]
end

val create : Scope.t -> Signal.t I.t -> Signal.t O.t
