(* Tests for the X semantics of the four state simulator.

   Under the default [Undefined] initial state a signal nothing has driven yet is X, so
   the simulator has to answer what a clock, a condition, or a memory address which is X
   or Z does. It follows a default mode RTL simulator (GHDL, or Xcelium without
   x-pessimism options):

   - an edge needs a transition between two pure levels, so an undefined clock never ticks
     a register;
   - an [if] condition which is X or Z is not true, so the branch it guards - a reset, a
     clear, a register enable, a memory write - simply does not fire. No X is injected;
   - a memory read at an X or Z address returns all X, and an (enabled) write to one is
     dropped. *)

open! Core
open Hardcaml
module Sim = Event_driven_sim.Simulator
module Evsim = Hardcaml_event_driven_sim.Four_state_simulator
module Four_state_logic = Hardcaml_event_driven_sim.Four_state_logic
module Two_state_logic = Hardcaml_event_driven_sim.Two_state_logic

let ( !! ) = Sim.( !! )
let ( <-- ) = Sim.( <-- )
let x width = Four_state_logic.don't_care width

(* The value a signal powers up with, before any process has run. *)
let print_power_up_value name signal =
  printf "power up %s=%s\n" name (Four_state_logic.to_string !!signal)
;;

let trace name signal = Evsim.Simulator.Debug.print_signal name signal

(* Apply [drives] - a list of (time, what to drive) - from a single process, so that they
   may all drive the same signals. *)
let drive_at_times drives =
  let open Sim.Async in
  Sim.Async.create_process (fun () ->
    let%bind () =
      List.fold drives ~init:Deferred.unit ~f:(fun acc (time, f) ->
        let%bind () = acc in
        let%map () = delay time in
        f ())
    in
    wait_forever ())
;;

module Register = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; reset : 'a
      ; enable : 'a
      ; d : 'a [@bits 4]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t = { q : 'a [@bits 4] } [@@deriving hardcaml]
  end

  module Sim_interface = Evsim.With_interface (I) (O)

  let create (i : _ I.t) =
    { O.q =
        Signal.reg
          (Signal.Reg_spec.create () ~clock:i.clock ~reset:i.reset)
          ~enable:i.enable
          i.d
    }
  ;;

  (* [drives] happen relative to each other, with the times chosen so that they land
     between the clock edges generated at t=10, 30, 50 ... *)
  let test ~time_limit drives =
    let { Sim_interface.processes; input; output; internal = _; memories = _ } =
      Sim_interface.create create
    in
    let input = I.map input ~f:(fun port -> port.signal) in
    let output = O.map output ~f:(fun port -> port.signal) in
    print_power_up_value "q" output.q;
    let sim =
      Sim.create
        (processes
         @ [ trace "q" output.q
             (* A free running clock, driven low at t=0 so that it has real edges. *)
           ; Sim_interface.create_clock input.clock ~time:10
           ; drive_at_times (drives input)
           ])
    in
    Sim.run sim ~time_limit
  ;;
end

let%expect_test "an X clock never ticks a register" =
  let { Register.Sim_interface.processes; input; output; internal = _; memories = _ } =
    Register.Sim_interface.create Register.create
  in
  let input = Register.I.map input ~f:(fun port -> port.signal) in
  let output = Register.O.map output ~f:(fun port -> port.signal) in
  print_power_up_value "q" output.q;
  let sim =
    Sim.create
      (processes
       @ [ trace "q" output.q
         ; drive_at_times
             [ ( 0
               , fun () ->
                   input.enable <-- Four_state_logic.of_string "1";
                   input.reset <-- Four_state_logic.of_string "0";
                   input.d <-- Four_state_logic.of_string "0001" )
               (* The clock has not been driven, so it is X. X -> 1 is not a rising edge,
                  and neither is 1 -> 0 -> ... until the clock has been at a pure low. *)
             ; (10, fun () -> input.clock <-- Four_state_logic.of_string "1")
             ; (10, fun () -> input.clock <-- Four_state_logic.of_string "0")
               (* 0 -> 1 is a real rising edge. *)
             ; (10, fun () -> input.clock <-- Four_state_logic.of_string "1")
               (* Let the clock go back to X: it stops ticking again. *)
             ; ( 10
               , fun () ->
                   input.d <-- Four_state_logic.of_string "0010";
                   input.clock <-- x 1 )
             ; (10, fun () -> input.clock <-- Four_state_logic.of_string "1")
             ; (10, fun () -> input.clock <-- Four_state_logic.of_string "0")
             ; (10, fun () -> input.clock <-- Four_state_logic.of_string "1")
             ]
         ])
  in
  Sim.run sim ~time_limit:100;
  (* [q] is X until the first pure 0 -> 1 transition at t=30, and holds its value across
     the X clock at t=40..50, capturing again at the pure edge at t=70. *)
  [%expect
    {|
    power up q=XXXX
    t=30 q=0001
    t=70 q=0010
    |}]
;;

let%expect_test "an X reset is not taken" =
  Register.test ~time_limit:100 (fun input ->
    [ ( 0
      , fun () ->
          input.Register.I.enable <-- Four_state_logic.of_string "1";
          input.d <-- Four_state_logic.of_string "0101" )
      (* [reset] has not been driven, so it is X. An X reset is not at its (high) level,
         so it is not taken and the register clocks normally at t=10. *)
    ; (25, fun () -> input.reset <-- Four_state_logic.of_string "1")
      (* Release the reset while the clock is low. [Ops.is_edge] compares against the
         signal's last changed value, so releasing a reset while the clock is high would
         look like a rising edge and capture. *)
    ; (20, fun () -> input.reset <-- Four_state_logic.of_string "0")
    ]);
  (* [q] captures through the X reset at t=10, resets asynchronously when [reset] really
     goes high at t=25, and captures again at the first edge after it is released. *)
  [%expect
    {|
    power up q=XXXX
    t=10 q=0101
    t=25 q=0000
    t=50 q=0101
    |}]
;;

let%expect_test "an X enable does not capture" =
  Register.test ~time_limit:100 (fun input ->
    [ ( 0
      , fun () ->
          input.Register.I.reset <-- Four_state_logic.of_string "0";
          input.d <-- Four_state_logic.of_string "0011" )
      (* [enable] has not been driven, so it is X: not true, so the edges at t=10 and t=30
         do not capture. *)
    ; (45, fun () -> input.enable <-- Four_state_logic.of_string "1")
    ; (20, fun () -> input.enable <-- x 1)
    ; (0, fun () -> input.d <-- Four_state_logic.of_string "0100")
    ; (20, fun () -> input.enable <-- Four_state_logic.of_string "1")
    ]);
  (* [q] captures only at the edges where [enable] is a real high: t=50 and t=90. *)
  [%expect
    {|
    power up q=XXXX
    t=50 q=0011
    t=90 q=0100
    |}]
;;

let%expect_test "[initialize_to] is honoured" =
  let module I = struct
    type 'a t = { clock : 'a } [@@deriving hardcaml]
  end
  in
  let module O = struct
    type 'a t = { q : 'a [@bits 8] } [@@deriving hardcaml]
  end
  in
  let module Sim_interface = Evsim.With_interface (I) (O) in
  let create (i : _ I.t) =
    { O.q =
        Signal.reg
          (Signal.Reg_spec.create () ~clock:i.clock)
          ~initialize_to:(Bits.of_int_trunc ~width:8 0xab)
          (Signal.of_int_trunc ~width:8 0xcd)
    }
  in
  let { Sim_interface.processes; input = _; output; internal = _; memories = _ } =
    Sim_interface.create create
  in
  let sim = Sim.create processes in
  Sim.stabilise sim;
  (* The register powers up at [initialize_to] rather than X, and there is no clock to
     tick it away from it. *)
  print_s [%sexp (!!(output.q.signal) : Four_state_logic.t)];
  [%expect {| 10101011 |}]
;;

module Memory = struct
  let size = 4
  let data_width = 8

  module I = struct
    type 'a t =
      { clock : 'a
      ; write_enable : 'a
      ; write_address : 'a [@bits 2]
      ; write_data : 'a [@bits data_width]
      ; read_enable : 'a
      ; read_address : 'a [@bits 2]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { read_data : 'a [@bits data_width]
      ; registered_read_data : 'a [@bits data_width]
      }
    [@@deriving hardcaml]
  end

  module Sim_interface = Evsim.With_interface (I) (O)

  let create (i : _ I.t) =
    let read_data =
      (Signal.multiport_memory
         size
         ~initialize_to:
           (Array.init size ~f:(fun i -> Bits.of_int_trunc ~width:data_width (i + 1)))
         ~write_ports:
           [| { write_clock = i.clock
              ; write_enable = i.write_enable
              ; write_address = i.write_address
              ; write_data = i.write_data
              }
           |]
         ~read_addresses:[| i.read_address |]).(0)
    in
    (* Hardcaml memory read ports are combinational. A synchronous read port with an
       enable is a combinational read followed by an enabled register, so the read enable
       is just a register enable. *)
    { O.read_data
    ; registered_read_data =
        Signal.reg
          (Signal.Reg_spec.create () ~clock:i.clock)
          ~enable:i.read_enable
          read_data
    }
  ;;

  let test ~time_limit drives =
    let { Sim_interface.processes; input; output; internal = _; memories = _ } =
      Sim_interface.create create
    in
    let input = I.map input ~f:(fun port -> port.signal) in
    let output = O.map output ~f:(fun port -> port.signal) in
    print_power_up_value "read_data" output.read_data;
    print_power_up_value "registered_read_data" output.registered_read_data;
    let sim =
      Sim.create
        (processes
         @ [ trace "read_data" output.read_data
           ; trace "registered_read_data" output.registered_read_data
           ; Sim_interface.create_clock input.clock ~time:10
           ; drive_at_times (drives input)
           ])
    in
    Sim.run sim ~time_limit
  ;;
end

let%expect_test "a write with an X write enable does not fire" =
  Memory.test ~time_limit:60 (fun input ->
    [ ( 0
      , fun () ->
          input.Memory.I.read_enable <-- Four_state_logic.of_string "1";
          input.read_address <-- Four_state_logic.of_string "00";
          (* A pure address, but nothing drives [write_enable], so it is X. The condition
             is not true and the write does not fire - the address is not even looked at. *)
          input.write_address <-- Four_state_logic.of_string "00";
          input.write_data <-- Four_state_logic.of_string "11111111" )
      (* Once the enable is a real high the write goes through. *)
    ; (35, fun () -> input.write_enable <-- Four_state_logic.of_string "1")
    ]);
  (* Address 0 holds its initial 1 across the edges at t=10 and t=30, and takes the
     written value at the first edge with a real write enable, t=50. *)
  [%expect
    {|
    power up read_data=XXXXXXXX
    power up registered_read_data=XXXXXXXX
    t=0 read_data=00000001
    t=10 registered_read_data=00000001
    t=50 read_data=11111111
    |}]
;;

let%expect_test "a write to an X write address is dropped" =
  Memory.test ~time_limit:60 (fun input ->
    [ ( 0
      , fun () ->
          input.Memory.I.read_enable <-- Four_state_logic.of_string "1";
          input.read_address <-- Four_state_logic.of_string "00";
          (* A real write enable, but nothing drives [write_address], so it is X: the
             write is dropped rather than corrupting the memory. *)
          input.write_enable <-- Four_state_logic.of_string "1";
          input.write_data <-- Four_state_logic.of_string "11111111" )
    ; (35, fun () -> input.write_address <-- Four_state_logic.of_string "00")
    ]);
  (* Nothing anywhere in the memory changes until the address is defined at t=35; the
     write then lands at the next edge, t=50. *)
  [%expect
    {|
    power up read_data=XXXXXXXX
    power up registered_read_data=XXXXXXXX
    t=0 read_data=00000001
    t=10 registered_read_data=00000001
    t=50 read_data=11111111
    |}]
;;

let%expect_test "a read at an X read address returns all X" =
  Memory.test ~time_limit:60 (fun input ->
    [ ( 0
      , fun () ->
          input.Memory.I.read_enable <-- Four_state_logic.of_string "1";
          input.write_enable <-- Four_state_logic.of_string "0";
          (* Nothing drives [read_address], so it is X and the (combinational) read data
             is all X. *)
          () )
    ; (35, fun () -> input.read_address <-- Four_state_logic.of_string "10")
    ; (20, fun () -> input.read_address <-- x 2)
    ]);
  (* [read_data] is X while the address is X, holds the memory's contents at address 2
     from t=35, and goes back to X when the address does at t=55. The registered read
     captures whatever the combinational read gives it at each edge. *)
  [%expect
    {|
    power up read_data=XXXXXXXX
    power up registered_read_data=XXXXXXXX
    t=35 read_data=00000011
    t=50 registered_read_data=00000011
    t=55 read_data=XXXXXXXX
    |}]
;;

let%expect_test "a read with an X read enable does not capture" =
  Memory.test ~time_limit:60 (fun input ->
    [ ( 0
      , fun () ->
          input.Memory.I.write_enable <-- Four_state_logic.of_string "0";
          input.read_address <-- Four_state_logic.of_string "01";
          (* Nothing drives [read_enable], so it is X: the read register does not capture
             and holds its power up X. *)
          () )
    ; (35, fun () -> input.read_enable <-- Four_state_logic.of_string "1")
    ; (20, fun () -> input.read_enable <-- x 1)
    ; (0, fun () -> input.read_address <-- Four_state_logic.of_string "11")
    ]);
  (* [registered_read_data] captures only at t=50, the one edge where [read_enable] is a
     real high; the address change at t=55 is never captured. *)
  [%expect
    {|
    power up read_data=XXXXXXXX
    power up registered_read_data=XXXXXXXX
    t=0 read_data=00000010
    t=50 registered_read_data=00000010
    t=55 read_data=00000100
    |}]
;;

let show_logic_primitives
  (type a)
  (module Logic : Hardcaml_event_driven_sim.Logic.S with type t = a)
  ~values
  =
  printf "undefined 2 = %s\n" (Logic.to_string (Logic.undefined 2));
  List.iter values ~f:(fun value ->
    printf
      "%s: is_pure=%b is_true=%b is_false=%b\n"
      (Logic.to_string value)
      (Logic.is_pure value)
      (Logic.is_true value)
      (Logic.is_false value));
  List.iter values ~f:(fun last ->
    List.iter values ~f:(fun value ->
      printf
        "%s -> %s: is_rising_edge=%b is_falling_edge=%b\n"
        (Logic.to_string last)
        (Logic.to_string value)
        (Logic.is_rising_edge ~last value)
        (Logic.is_falling_edge ~last value)))
;;

let%expect_test "two state logic primitives" =
  show_logic_primitives (module Two_state_logic) ~values:[ Bits.gnd; Bits.vdd ];
  [%expect
    {|
    undefined 2 = 00
    0: is_pure=true is_true=false is_false=true
    1: is_pure=true is_true=true is_false=false
    0 -> 0: is_rising_edge=false is_falling_edge=false
    0 -> 1: is_rising_edge=true is_falling_edge=false
    1 -> 0: is_rising_edge=false is_falling_edge=true
    1 -> 1: is_rising_edge=false is_falling_edge=false
    |}]
;;

let%expect_test "four state logic primitives" =
  show_logic_primitives
    (module Four_state_logic)
    ~values:(List.map [ "0"; "1"; "X"; "Z" ] ~f:Four_state_logic.of_string);
  [%expect
    {|
    undefined 2 = XX
    0: is_pure=true is_true=false is_false=true
    1: is_pure=true is_true=true is_false=false
    X: is_pure=false is_true=false is_false=false
    Z: is_pure=false is_true=false is_false=false
    0 -> 0: is_rising_edge=false is_falling_edge=false
    0 -> 1: is_rising_edge=true is_falling_edge=false
    0 -> X: is_rising_edge=false is_falling_edge=false
    0 -> Z: is_rising_edge=false is_falling_edge=false
    1 -> 0: is_rising_edge=false is_falling_edge=true
    1 -> 1: is_rising_edge=false is_falling_edge=false
    1 -> X: is_rising_edge=false is_falling_edge=false
    1 -> Z: is_rising_edge=false is_falling_edge=false
    X -> 0: is_rising_edge=false is_falling_edge=false
    X -> 1: is_rising_edge=false is_falling_edge=false
    X -> X: is_rising_edge=false is_falling_edge=false
    X -> Z: is_rising_edge=false is_falling_edge=false
    Z -> 0: is_rising_edge=false is_falling_edge=false
    Z -> 1: is_rising_edge=false is_falling_edge=false
    Z -> X: is_rising_edge=false is_falling_edge=false
    Z -> Z: is_rising_edge=false is_falling_edge=false
    |}]
;;
