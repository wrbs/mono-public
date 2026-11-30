open! Core
open! Hardcaml

(** The system clock and the VGA pixel clock, both from [clock_100] through one MMCM (the
    CPU's memory -> address path doesn't fit in 10ns). *)

(** Not exactly representable: rounded to the nearest Hz. *)
val clock_hz : int

(** Exactly [Ppu.vga_clock_hz]. *)
val vga_clock_hz : int

module I : sig
  type 'a t =
    { clock_100 : 'a
    ; reset : 'a
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t =
    { clock : 'a
    ; vga_clock : 'a
    ; locked : 'a
    }
  [@@deriving hardcaml]
end

val create : Scope.t -> Signal.t I.t -> Signal.t O.t
val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
