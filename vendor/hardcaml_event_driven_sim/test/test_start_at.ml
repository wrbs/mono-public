(* Tests for [Config.register_start_at] and [Config.memory_start_at], which control how
   registers and memories without an explicit [initialize_to] power up:

   - [Undefined] starts at the logic type's undefined value - all X for four state logic,
     zero for two state logic;
   - [Zero] forces zero;
   - [Randomized] fills them from the given random state. *)

open! Core
open Hardcaml
module Sim = Event_driven_sim.Simulator

let ( !! ) = Sim.( !! )

module I = struct
  type 'a t = { clock : 'a } [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { q : 'a [@bits 4]
    ; mem_0 : 'a [@bits 8]
    ; mem_1 : 'a [@bits 8]
    }
  [@@deriving hardcaml]
end

(* A register and a memory, neither with an [initialize_to]. The clock is never driven, so
   both hold their power up values. *)
let create (i : _ I.t) =
  let q =
    Signal.reg
      (Signal.Reg_spec.create () ~clock:i.clock)
      (Signal.of_unsigned_int ~width:4 5)
  in
  let reads =
    Signal.multiport_memory
      4
      ~write_ports:
        [| { write_clock = i.clock
           ; write_enable = Signal.gnd
           ; write_address = Signal.zero 2
           ; write_data = Signal.zero 8
           }
        |]
      ~read_addresses:
        [| Signal.of_unsigned_int ~width:2 0; Signal.of_unsigned_int ~width:2 1 |]
  in
  { O.q; mem_0 = reads.(0); mem_1 = reads.(1) }
;;

module Make (Evsim : Hardcaml_event_driven_sim.S) = struct
  module Sim_interface = Evsim.With_interface (I) (O)

  let test ~register_start_at ~memory_start_at =
    let { Sim_interface.processes; input = _; output; internal = _; memories = _ } =
      Sim_interface.create
        ~config:{ Evsim.Config.default with register_start_at; memory_start_at }
        create
    in
    (* Stabilise so the power up values propagate to the output wires: the clock never
       ticks, so [q] still holds the register's power up value and the combinational
       memory reads show the memory's power up contents. *)
    let sim = Sim.create processes in
    Sim.stabilise sim;
    printf "q=%s\n" (Evsim.Logic.to_string !!(output.q.signal));
    printf "mem[0]=%s\n" (Evsim.Logic.to_string !!(output.mem_0.signal));
    printf "mem[1]=%s\n" (Evsim.Logic.to_string !!(output.mem_1.signal))
  ;;
end

module Four_state = Make (Hardcaml_event_driven_sim.Four_state_simulator)
module Two_state = Make (Hardcaml_event_driven_sim.Two_state_simulator)

let%expect_test "four state start at modes" =
  Four_state.test ~register_start_at:Undefined ~memory_start_at:Zero;
  [%expect
    {|
    q=XXXX
    mem[0]=00000000
    mem[1]=00000000
    |}];
  Four_state.test ~register_start_at:Undefined ~memory_start_at:Undefined;
  [%expect
    {|
    q=XXXX
    mem[0]=XXXXXXXX
    mem[1]=XXXXXXXX
    |}];
  Four_state.test ~register_start_at:Zero ~memory_start_at:Zero;
  [%expect
    {|
    q=0000
    mem[0]=00000000
    mem[1]=00000000
    |}];
  Four_state.test
    ~register_start_at:(Randomized (Splittable_random.of_int 0))
    ~memory_start_at:(Randomized (Splittable_random.of_int 1));
  [%expect
    {|
    q=1010
    mem[0]=11010101
    mem[1]=01111010
    |}]
;;

let%expect_test "two state start at modes" =
  (* Two state logic has no X, so [Undefined] is zero. *)
  Two_state.test ~register_start_at:Undefined ~memory_start_at:Undefined;
  [%expect
    {|
    q=0000
    mem[0]=00000000
    mem[1]=00000000
    |}];
  Two_state.test
    ~register_start_at:(Randomized (Splittable_random.of_int 0))
    ~memory_start_at:(Randomized (Splittable_random.of_int 1));
  [%expect
    {|
    q=1010
    mem[0]=11010101
    mem[1]=01111010
    |}]
;;
