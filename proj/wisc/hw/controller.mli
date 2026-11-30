open! Core
open! Hardcaml
open! Wisc

module I : sig
  type 'a t =
    { clocking : 'a Clocking.t
    ; mem_response : 'a Mem.Response.t
    ; from_host : 'a Uart.t
    ; log : 'a With_valid.t
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t =
    { clear' : 'a
    ; mem_request : 'a Mem.Request.t
    ; to_host : 'a Uart.t
    ; log_ready : 'a
    ; error : 'a
    }
  [@@deriving hardcaml]
end

val create : Scope.t -> Signal.t I.t -> Signal.t O.t
