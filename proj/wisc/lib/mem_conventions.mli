open! Core
open! Ints

val mapper_reg : U16.t
val buttons_reg : U16.t

(** read: [0x8000 | event] or 0 if no key event is queued, no side effects (see
    [Wisc_hw.Ps2.Event]); write: drop the oldest event *)
val keyboard_reg : U16.t

(** write: send the low byte to the PS/2 device (e.g. F4, ED); read: 1 while sending *)
val keyboard_send_reg : U16.t

(** write: send the word to the host's log (blocks until it's taken for sending); read: 0 *)
val log_reg : U16.t

val switches_reg : U16.t

module Banks : sig
  val set_default : U16.t
  val set_both : hi:int -> lo:int -> U16.t
  val set_hi : int -> U16.t
  val set_lo : int -> U16.t
  val vram : int
  val screen_left : int
  val screen_right : int
end

module Vram_offsets : sig
  val bg_graphics : int
  val fg_graphics : int
  val font : int
  val palette : int
end
