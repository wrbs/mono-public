open! Core
open! Hardcaml

(** PS/2 host (the Nexys A7's USB HID host presents a USB keyboard / mouse as PS/2).
    Receives one event per byte from the device, with the F0 / E0 prefixes folded into
    flags, and can send command bytes to it. *)

module Event : sig
  type 'a t =
    { valid : 'a
    ; code : 'a (** scancode set 2, or a response byte *)
    ; release : 'a
    ; extended : 'a
    }
  [@@deriving hardcaml]

  (** [0x8000 | extended << 9 | release << 8 | code] *)
  val to_word : Signal.t t -> Signal.t
end

module Pins : sig
  type 'a t =
    { clock : 'a
    ; data : 'a
    }
  [@@deriving hardcaml]
end

(** The lines are open-drain: pull low, or release to the pull-up. *)
module Drive : sig
  type 'a t =
    { clock_low : 'a
    ; data_low : 'a
    }
  [@@deriving hardcaml]
end

module I : sig
  type 'a t =
    { clocking : 'a Clocking.t
    ; pins : 'a Pins.t
    ; send : 'a (** pulse: send [send_byte] to the device (ignored while [sending]) *)
    ; send_byte : 'a
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t =
    { event : 'a Event.t
    ; drive : 'a Drive.t
    ; sending : 'a
    }
  [@@deriving hardcaml]
end

val create : Scope.t -> Signal.t I.t -> Signal.t O.t
