open Hardcaml.Signal

module Test (Simulator : Hardcaml_event_driven_sim.S) = struct
  open Simulator

  let bits = 4

  module I = struct
    type 'a t =
      { a : 'a [@bits bits]
      ; b : 'a [@bits bits]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t = { c : 'a [@bits bits] } [@@deriving hardcaml]
  end

  let f i = { O.c = i.I.a +: i.I.b }

  (* Count [a] up from zero, one step every 10 time units.

     In a four state simulation nothing drives [a] to begin with, so it is X, and [X + 1]
     is X - the count would never start. The testbench therefore drives a defined value at
     time 0 before it starts counting. This is a no-op in the two state simulator, where
     signals already start at zero. *)
  let count_up_from_zero (a : Logic.t Event_driven_sim.Simulator.Signal.t) =
    let open Logic in
    let open Simulator in
    Process.create
      [ !&a ]
      (let is_initial_run = ref true in
       fun () ->
         let current =
           if !is_initial_run
           then (
             is_initial_run := false;
             a <-- zero bits;
             zero bits)
           else !!a
         in
         (a <--- current +:. 1) ~delay:10)
  ;;

  let%expect_test "adder" =
    let open Logic in
    let open Simulator in
    let module Sim_interface = With_interface (I) (O) in
    let { Sim_interface.processes; input; output; internal = _; memories = _ } =
      Sim_interface.create f
    in
    let input = I.map input ~f:(fun v -> v.signal) in
    let output = O.map output ~f:(fun v -> v.signal) in
    let sim =
      create
        (processes
         @ [ Debug.print_signal "c" output.O.c
           ; Process.create [] (fun () -> input.I.b <-- of_string "1000")
           ; count_up_from_zero input.I.a
           ])
    in
    run ~time_limit:100 sim;
    [%expect
      {|
      t=0 c=1000
      t=10 c=1001
      t=20 c=1010
      t=30 c=1011
      t=40 c=1100
      t=50 c=1101
      t=60 c=1110
      t=70 c=1111
      t=80 c=0000
      t=90 c=0001
      |}]
  ;;

  (* The two simulators trace into different waveform representations, so the wave data
     this produces differs between them and it is tested by each instantiation of [Test]
     rather than here. *)
  let waveform_test () =
    let open Logic in
    let open Simulator in
    let module Sim_interface = With_interface (I) (O) in
    let waves, { Sim_interface.ports_and_processes = _; simulator } =
      Sim_interface.with_waveterm f (fun input _ ->
        let input = I.map input ~f:(fun v -> v.signal) in
        [ Process.create [] (fun () -> input.I.b <-- of_string "1000")
        ; count_up_from_zero input.I.a
        ])
    in
    run ~time_limit:100 simulator;
    Core.print_s [%message (waves : Hardcaml_waveterm.Waveform.t)];
    Hardcaml_waveterm.Waveform.expect waves ~wave_scale:(-2)
  ;;
end

module%test Four_state = struct
  include Test (Hardcaml_event_driven_sim.Four_state_simulator)

  let%expect_test "waveform" =
    waveform_test ();
    [%expect
      {|
      (waves
       (By_mutable_event_four_state
        (((name a) (width 4) (typ Input) (wave_format (Bit_or Hex))
          (wave_data
           ((time (0 10 20 30 40 50 60 70 80 90))
            (data (0000 0001 0010 0011 0100 0101 0110 0111 1000 1001))
            (num_events 10) (width 4) (max_time 90))))
         ((name b) (width 4) (typ Input) (wave_format (Bit_or Hex))
          (wave_data
           ((time (0)) (data (1000)) (num_events 1) (width 4) (max_time 90))))
         ((name c) (width 4) (typ Output) (wave_format (Bit_or Hex))
          (wave_data
           ((time (0 10 20 30 40 50 60 70 80 90))
            (data (1000 1001 1010 1011 1100 1101 1110 1111 0000 0001))
            (num_events 10) (width 4) (max_time 90)))))))
      ┌Signals────────┐┌Waves──────────────────────────────────────────────┐
      │               ││───┬──┬───┬──┬──┬───┬──┬──┬───┬                    │
      │a              ││ 0 │1 │2  │3 │4 │5  │6 │7 │8  │                    │
      │               ││───┴──┴───┴──┴──┴───┴──┴──┴───┴                    │
      │               ││───────────────────────────────                    │
      │b              ││ 8                                                 │
      │               ││───────────────────────────────                    │
      │               ││───┬──┬───┬──┬──┬───┬──┬──┬───┬                    │
      │c              ││ 8 │9 │A  │B │C │D  │E │F │0  │                    │
      │               ││───┴──┴───┴──┴──┴───┴──┴──┴───┴                    │
      └───────────────┘└───────────────────────────────────────────────────┘
      15930f6115731afc6ad189fe92a02a6a
      |}]
  ;;
end

module%test Two_state = struct
  include Test (Hardcaml_event_driven_sim.Two_state_simulator)

  let%expect_test "waveform" =
    waveform_test ();
    [%expect
      {|
      (waves
       (By_mutable_event
        (((name a) (width 4) (typ Input) (wave_format (Bit_or Hex))
          (wave_data
           ((time (0 10 20 30 40 50 60 70 80 90))
            (data (0000 0001 0010 0011 0100 0101 0110 0111 1000 1001)) (length 10)
            (width 4) (max_time 90))))
         ((name b) (width 4) (typ Input) (wave_format (Bit_or Hex))
          (wave_data ((time (0)) (data (1000)) (length 1) (width 4) (max_time 90))))
         ((name c) (width 4) (typ Output) (wave_format (Bit_or Hex))
          (wave_data
           ((time (0 10 20 30 40 50 60 70 80 90))
            (data (1000 1001 1010 1011 1100 1101 1110 1111 0000 0001)) (length 10)
            (width 4) (max_time 90)))))))
      ┌Signals────────┐┌Waves──────────────────────────────────────────────┐
      │               ││───┬──┬───┬──┬──┬───┬──┬──┬───┬                    │
      │a              ││ 0 │1 │2  │3 │4 │5  │6 │7 │8  │                    │
      │               ││───┴──┴───┴──┴──┴───┴──┴──┴───┴                    │
      │               ││───────────────────────────────                    │
      │b              ││ 8                                                 │
      │               ││───────────────────────────────                    │
      │               ││───┬──┬───┬──┬──┬───┬──┬──┬───┬                    │
      │c              ││ 8 │9 │A  │B │C │D  │E │F │0  │                    │
      │               ││───┴──┴───┴──┴──┴───┴──┴──┴───┴                    │
      └───────────────┘└───────────────────────────────────────────────────┘
      81982fc4a3975f302301e3802aaab734
      |}]
  ;;
end
