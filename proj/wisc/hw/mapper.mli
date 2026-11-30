open! Core
open! Hardcaml
open! Signal
open! Wisc

module Vram : sig
  type 'a t =
    { left_tile : 'a
    ; right_tile : 'a
    ; font : 'a
    ; fg_graphics : 'a
    ; bg_graphics : 'a
    ; palette : 'a
    }
  [@@deriving sexp_of]

  module Addr : sig
    type nonrec 'a t = 'a t

    include Hardcaml.Interface.S with type 'a t := 'a t
  end

  module Data : sig
    type nonrec 'a t = 'a t

    include Hardcaml.Interface.S with type 'a t := 'a t
  end
end

module From_ppu : sig
  type 'a t =
    { addr : 'a Vram.Addr.t
    ; frame_parity : 'a
    }
  [@@deriving hardcaml]
end

module To_ppu : sig
  type 'a t =
    { render_enable : 'a
    ; data : 'a Vram.Data.t
    }
  [@@deriving hardcaml]
end

module Board_input : sig
  module Buttons : sig
    type 'a t =
      { u : 'a
      ; d : 'a
      ; l : 'a
      ; r : 'a
      ; c : 'a
      }
    [@@deriving hardcaml]
  end

  type 'a t =
    { buttons : 'a Buttons.t
    ; switches : 'a
    ; ps2 : 'a Ps2.Pins.t
    }
  [@@deriving hardcaml]
end

module I : sig
  type 'a t =
    { clocking : 'a Clocking.t
    ; request : 'a Mem.Request.t
    ; ppu_clock : 'a
    ; from_ppu : 'a From_ppu.t
    ; board_input : 'a Board_input.t
    ; log_ready : 'a
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t =
    { to_ppu : 'a To_ppu.t
    ; response : 'a Mem.Response.t
    ; ps2_drive : 'a Ps2.Drive.t
    ; log : 'a With_valid.t
    }
  [@@deriving hardcaml]
end

val create : Scope.t -> Signal.t I.t -> Signal.t O.t
