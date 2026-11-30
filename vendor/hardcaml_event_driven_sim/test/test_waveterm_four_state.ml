open! Core
open Hardcaml
open Hardcaml_event_driven_sim
module Evsim = Hardcaml_event_driven_sim.Four_state_simulator

(* A tri-state style bus: [data] is passed through to [data_out] while [enable] is high,
   and pulled to 0 otherwise. *)
module I = struct
  type 'a t =
    { enable : 'a [@bits 1]
    ; data : 'a [@bits 4]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = { data_out : 'a [@bits 4] } [@@deriving hardcaml]
end

let bus ({ enable; data } : Signal.t I.t) =
  { O.data_out = Signal.mux2 enable data (Signal.zero 4) }
;;

(* Waveforms traced from the four state simulator record X and Z as well as 0 and 1. Buses
   show a per digit X or Z, and bit lines draw X on the high line and Z on the low line. *)
let%expect_test "four state waveforms show X and Z" =
  let open Evsim.Simulator in
  let open Evsim.Logic in
  let module Sim_interface = Evsim.With_interface (I) (O) in
  let waves, { Sim_interface.ports_and_processes = _; simulator } =
    Sim_interface.with_waveterm bus (fun input _output ->
      let input = I.map input ~f:(fun v -> v.signal) in
      [ Process.create [] (fun () ->
          (* Nobody is driving the bus to begin with, which we model by driving X onto it.
             The inputs - and the output computed from them - trace as X until t=10. *)
          input.I.enable <-- Four_state_logic.don't_care 1;
          input.I.data <-- Four_state_logic.don't_care 4;
          (input.I.enable <--- of_string "1") ~delay:10;
          (input.I.data <--- of_string "0011") ~delay:10;
          (* Let go of the data bus, and then of the enable line: both trace as Z. While
             [enable] is a pure 1 the mux passes the high-impedance data straight through,
             so [data_out] traces as Z too. Once [enable] itself goes Z the select is
             impure and the mux output is X. *)
          (input.I.data <--- Four_state_logic.high_impedance 4) ~delay:20;
          (input.I.enable <--- Four_state_logic.high_impedance 1) ~delay:30;
          (input.I.data <--- of_string "0101") ~delay:40;
          (* Drive the enable line again at the end of the simulation. *)
          (input.I.enable <--- of_string "1") ~delay:50)
      ])
  in
  run ~time_limit:60 simulator;
  Hardcaml_waveterm.Waveform.print waves ~wave_scale:(-1) ~display_width:50;
  [%expect
    {|
    ┌Signals───┐┌Waves───────────────────────────────┐
    │enable    ││XXXXX──────────┐         ┌          │
    │          ││               └ZZZZZZZZZ┘          │
    │          ││─────┬────┬─────────┬─────          │
    │data      ││ X   │3   │Z        │5              │
    │          ││─────┴────┴─────────┴─────          │
    │          ││─────┬────┬────┬─────────┬          │
    │data_out  ││ X   │3   │Z   │X        │          │
    │          ││─────┴────┴────┴─────────┴          │
    └──────────┘└────────────────────────────────────┘
    |}]
;;
