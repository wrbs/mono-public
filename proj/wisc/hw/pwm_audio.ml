open! Core
open! Hardcaml
open! Signal

module Output (Config : sig
    val sample_bits : int
  end) =
struct
  module I = struct
    type 'a t =
      { clocking : 'a Clocking.t
      ; sample : 'a [@bits Config.sample_bits]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t = { pwm_out : 'a } [@@deriving hardcaml]
  end

  let create scope =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"pwm_audio"
    @@ fun scope i ->
    let reg_spec = Clocking.to_spec i.clocking in
    let%hw count = counter reg_spec ~width:Config.sample_bits in
    let%hw cur_sample = reg reg_spec i.sample ~enable:(all_bits_set count) in
    let pwm_out = reg reg_spec (count <: cur_sample) in
    { pwm_out }
  ;;
end

let%expect_test "pwm frequencies" =
  let clock_freq = 50_000_000.0 in
  let pwm_freq bits =
    let clock_duration = 1. /. clock_freq in
    let num_clocks = Int.pow 2 bits |> Int.to_float in
    1. /. (clock_duration *. num_clocks)
  in
  print_s [%message (pwm_freq 8 : float) (pwm_freq 16 : float)];
  [%expect {| (("pwm_freq 8" 195312.5) ("pwm_freq 16" 762.939453125)) |}]
;;
