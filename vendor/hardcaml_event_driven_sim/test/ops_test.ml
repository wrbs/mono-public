open! Core
open Hardcaml.Signal
open Hardcaml_event_driven_sim.Four_state_simulator

(* Count [signal] up from zero, one step every [delay] time units.

   Signals nothing has driven yet are X in a four state simulation, and [X + 1] is X, so
   the count would never start. The testbench therefore drives a defined value at time 0
   before it starts counting. *)
let count_up_from_zero signal ~delay =
  let open Simulator in
  let width = Logic.width !!signal in
  Process.create
    [ !&signal ]
    (let is_initial_run = ref true in
     fun () ->
       let current =
         if !is_initial_run
         then (
           is_initial_run := false;
           signal <-- Logic.zero width;
           Logic.zero width)
         else !!signal
       in
       (signal <--- Logic.( +:. ) current 1) ~delay)
;;

let%expect_test "simple comb" =
  let open Simulator in
  let circuit =
    let a = of_string "01" +: of_string "10" in
    Hardcaml.Circuit.create_exn ~name:"const" [ output "a" a ]
  in
  let ops =
    Ops.circuit_to_processes
      circuit
      ~config:{ Hardcaml_event_driven_sim.Config.default with combine_wires = true }
  in
  let sim = Simulator.create (Ops.processes ops) in
  let outputs = Hardcaml.Circuit.outputs circuit in
  let a = List.nth_exn outputs 0 in
  Simulator.stabilise sim;
  print_s ([%sexp_of: Logic.t] !!(Ops.find_sim_signal ops a));
  [%expect {| 11 |}]
;;

let%expect_test "simple time" =
  let input = input "input" 2 in
  let circuit =
    let a = of_string "01" +: input in
    Hardcaml.Circuit.create_exn ~name:"timed" [ output "a" a ]
  in
  let ops =
    Ops.circuit_to_processes
      circuit
      ~config:{ Hardcaml_event_driven_sim.Config.default with combine_wires = true }
  in
  let inputs = Hardcaml.Circuit.inputs circuit in
  let sig_input = Ops.find_sim_signal ops (List.nth_exn inputs 0) in
  let outputs = Hardcaml.Circuit.outputs circuit in
  let sig_a = Ops.find_sim_signal ops (List.nth_exn outputs 0) in
  let open Simulator in
  let sim =
    create
      (Ops.processes ops
       @ [ count_up_from_zero sig_input ~delay:20; Debug.print_signal "a" sig_a ])
  in
  Simulator.run ~time_limit:201 sim;
  [%expect
    {|
    t=0 a=01
    t=20 a=10
    t=40 a=11
    t=60 a=00
    t=80 a=01
    t=100 a=10
    t=120 a=11
    t=140 a=00
    t=160 a=01
    t=180 a=10
    t=200 a=11
    |}]
;;

let%expect_test "signals optimized out" =
  let open struct
    module I = struct
      type 'a t =
        { a : 'a [@bits 2]
        ; b : 'a [@bits 2]
        }
      [@@deriving hardcaml]
    end

    module O = struct
      type 'a t = { c : 'a [@bits 2] } [@@deriving hardcaml]
    end

    let f i = { O.c = i.I.a +: of_string "01" }
  end in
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
         ; Process.create [] (fun () -> input.I.b <-- of_string "10")
         ; count_up_from_zero input.I.a ~delay:10
         ])
  in
  run ~time_limit:100 sim;
  [%expect
    {|
    t=0 c=01
    t=10 c=10
    t=20 c=11
    t=30 c=00
    t=40 c=01
    t=50 c=10
    t=60 c=11
    t=70 c=00
    t=80 c=01
    t=90 c=10
    |}]
;;
