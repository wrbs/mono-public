open! Core
open! Hardcaml

module I : sig
  type 'a t =
    { clock : 'a
    ; from_mapper : 'a Mapper.To_ppu.t
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t =
    { vga : 'a Hardcaml_hobby_boards.Nexys_a7_100t.Vga.O.t
    ; to_mapper : 'a Mapper.From_ppu.t
    }
  [@@deriving hardcaml]
end

val spec : Hardcaml_hobby_boards.Vga.Spec.t
val vga_clock_hz : int
val create : Scope.t -> Signal.t I.t -> Signal.t O.t
