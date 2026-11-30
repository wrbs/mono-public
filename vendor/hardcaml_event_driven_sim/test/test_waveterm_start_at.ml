(* Waveform traces must seed each signal with the value it actually holds at startup: the
   tracing process skips its first run, so a signal that is never written keeps the seed
   for the whole waveform. *)

open! Core
open Hardcaml
module Sim = Event_driven_sim.Simulator

module I = struct
  type 'a t = { clock : 'a } [@@deriving hardcaml]
end

module O = struct
  type 'a t = { q : 'a [@bits 4] } [@@deriving hardcaml]
end

(* A register without an [initialize_to], so it powers up per [register_start_at]. *)
let create (i : _ I.t) =
  let q =
    Signal.( -- )
      (Signal.reg
         (Signal.Reg_spec.create () ~clock:i.clock)
         (Signal.of_unsigned_int ~width:4 5))
      "q_reg"
  in
  { O.q }
;;

module Make (Evsim : Hardcaml_event_driven_sim.S) = struct
  module Sim_interface = Evsim.With_interface (I) (O)

  let test ~register_start_at =
    let waves, { Sim_interface.ports_and_processes = _; simulator } =
      Sim_interface.with_waveterm
        ~config:{ Evsim.Config.trace_all with register_start_at }
        create
        (fun (_ : _ I.t) (_ : _ O.t) -> [])
    in
    Sim.run ~time_limit:10 simulator;
    Hardcaml_waveterm.Waveform.print waves ~display_width:40
  ;;
end

module Four_state = Make (Hardcaml_event_driven_sim.Four_state_simulator)
module Two_state = Make (Hardcaml_event_driven_sim.Two_state_simulator)

let%expect_test "two state waveforms show the register's power up value" =
  Two_state.test ~register_start_at:(Randomized (Splittable_random.of_int 0));
  [%expect
    {|
    ┌Signals─┐┌Waves───────────────────────┐
    │clock   ││                            │
    │        ││────                        │
    │        ││────                        │
    │q       ││ A                          │
    │        ││────                        │
    │        ││────                        │
    │q_reg   ││ A                          │
    │        ││────                        │
    └────────┘└────────────────────────────┘
    |}];
  (* Control: a zero start really is all zeros. *)
  Two_state.test ~register_start_at:Zero;
  [%expect
    {|
    ┌Signals─┐┌Waves───────────────────────┐
    │clock   ││                            │
    │        ││────                        │
    │        ││────                        │
    │q       ││ 0                          │
    │        ││────                        │
    │        ││────                        │
    │q_reg   ││ 0                          │
    │        ││────                        │
    └────────┘└────────────────────────────┘
    |}]
;;

let%expect_test "four state waveforms show the register's power up value" =
  Four_state.test ~register_start_at:(Randomized (Splittable_random.of_int 0));
  [%expect
    {|
    ┌Signals─┐┌Waves───────────────────────┐
    │clock   ││XXXX                        │
    │        ││                            │
    │        ││────                        │
    │q       ││ A                          │
    │        ││────                        │
    │        ││────                        │
    │q_reg   ││ A                          │
    │        ││────                        │
    └────────┘└────────────────────────────┘
    |}];
  Four_state.test ~register_start_at:Undefined;
  [%expect
    {|
    ┌Signals─┐┌Waves───────────────────────┐
    │clock   ││XXXX                        │
    │        ││                            │
    │        ││────                        │
    │q       ││ X                          │
    │        ││────                        │
    │        ││────                        │
    │q_reg   ││ X                          │
    │        ││────                        │
    └────────┘└────────────────────────────┘
    |}]
;;
