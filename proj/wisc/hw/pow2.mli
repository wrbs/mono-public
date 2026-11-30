open! Core
open! Hardcaml

(** After [output_fract_bits] cycles, outputs the result *)
val create
  :  ?input_guard_bits:int
  -> ?output_guard_bits:int
  -> Scope.t
  -> Signal.Reg_spec.t
  -> input:Signal.t
  -> start:Signal.t
  -> output_fract_bits:int
  -> Signal.t With_valid.t * delay:int
