open! Core
open! Hardcaml
open! Wisc

module I : sig
  type 'a t =
    { clocking : 'a Clocking.t
    ; from_host : 'a Uart.t
    ; ppu_clock : 'a
    ; from_ppu : 'a Mapper.From_ppu.t
    ; board_input : 'a Mapper.Board_input.t
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t =
    { clear' : 'a
    ; to_host : 'a Uart.t
    ; to_ppu : 'a Mapper.To_ppu.t
    ; error : 'a
    ; ps2_drive : 'a Ps2.Drive.t
    }
  [@@deriving hardcaml]
end

val create : Scope.t -> Signal.t I.t -> Signal.t O.t
