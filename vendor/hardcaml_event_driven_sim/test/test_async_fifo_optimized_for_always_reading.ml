open Core

module Test (Logic : Hardcaml_event_driven_sim.Logic.S) = struct
  let data_width = 8

  module M = Hardcaml.Async_fifo.Make (struct
      let width = data_width
      let log2_depth = 2
      let optimize_for_same_clock_rate_and_always_reading = true
    end)

  module I = M.I
  module O = M.O

  (* [Logic.to_bool] raises on X, and in a four state simulation a signal is X until
     something drives it. [Logic.is_true] answers false for X and Z instead, and
     [is_defined_low] asks for a real low rather than "not high". Both are exactly the
     [to_bool] tests they replace in a two state simulation. *)
  let is_defined_low signal =
    Logic.is_false (Event_driven_sim.Simulator.Signal.read signal)
  ;;

  let reader_writer_test
    ?(half_period = 1)
    ?(print_waves = false)
    ?use_negedge_sync_chain
    ?time_limit
    ?(stop_writing_at = Int.max_value)
    ?(read_clock_skew = 0)
    ?(raise_on_output_error = true)
    ?(reader_glitch_at = Int.Set.empty)
    ?(reader_glitch_length = 1)
    ?(probability_write_enable = 1.0)
    ?(display_width = 90)
    ()
    =
    if read_clock_skew < 0
    then
      raise_s
        [%message
          "read_clock_skew should be a non-negative value" (read_clock_skew : int)];
    let time_limit =
      match time_limit with
      | None -> 50 * half_period
      | Some x -> x
    in
    let module Sim = Event_driven_sim.Simulator in
    let module Sim_interface = Hardcaml_event_driven_sim.With_interface (Logic) (I) (O) in
    let open Sim in
    let open Effect in
    let open Logic in
    let fifo =
      M.create
        ?use_negedge_sync_chain
        ~scope:(Hardcaml.Scope.create ~flatten_design:true ())
    in
    let q_read = Queue.create () in
    let q_write = Queue.create () in
    let waves, { Sim_interface.simulator = sim; _ } =
      Sim_interface.with_waveterm
        ~config:Hardcaml_event_driven_sim.Config.trace_all
        fifo
        (fun input output ->
           let input = I.map input ~f:(fun v -> v.signal) in
           let output = O.map output ~f:(fun v -> v.signal) in
           [ (* In a four state simulation the fifo's registers hold X until they are
                reset - unlike a two state simulation, they do not power up at zero. Drive
                a real reset pulse, released before the first rising clock edge. This does
                not change what the two state simulation does: resetting registers which
                are already zero to zero is not a change. *)
             create_process (fun h ->
               input.I.reset_write <-- of_string "1";
               input.I.reset_read <-- of_string "1";
               delay h 1;
               input.I.reset_write <-- of_string "0";
               input.I.reset_read <-- of_string "0";
               wait_forever h)
           ; create_process (fun h ->
               (* Give the clock a defined level before toggling it: a clock which goes X
                  -> 1 has no rising edge. *)
               input.I.clock_write <-- of_string "0";
               forever h (fun h ->
                 delay h half_period;
                 input.I.clock_write <-- of_string "1";
                 delay h half_period;
                 input.I.clock_write <-- of_string "0"))
           ; create_process (fun h ->
               let delay_maybe_glitch h dt =
                 if Set.mem reader_glitch_at (current_time ())
                 then delay h (dt + reader_glitch_length)
                 else delay h dt
               in
               input.I.clock_read <-- of_string "0";
               delay h read_clock_skew;
               forever h (fun h ->
                 delay_maybe_glitch h half_period;
                 input.I.clock_read <-- of_string "1";
                 delay_maybe_glitch h half_period;
                 input.I.clock_read <-- of_string "0"))
           ; Sim.Process.create [ !&(input.I.clock_write) ] (fun () ->
               if is_defined_low input.I.clock_write
               then
                 if current_time () >= stop_writing_at
                    || Float.(Random.float 1.0 > probability_write_enable)
                 then input.I.write_enable <-- of_string "0"
                 else (
                   input.I.write_enable <-- of_string "1";
                   let data = Random.int (1 lsl data_width) in
                   Queue.enqueue q_write data;
                   input.I.data_in <-- Logic.of_int_trunc ~width:data_width data))
           ; Sim.Process.create [ !&(input.I.clock_read) ] (fun () ->
               if is_defined_low input.I.clock_read && is_true !!(output.O.valid)
               then Queue.enqueue q_read (Logic.to_int_trunc !!(output.O.data_out)))
           ])
    in
    Sim.run ~time_limit sim;
    let result =
      if [%equal: int Queue.t] q_write q_read
      then (
        let num_elements = Queue.length q_write in
        Ok
          (sprintf
             "Validated that %d elements written and read all matches!\n"
             num_elements))
      else
        Or_error.error_s
          [%message
            "WRITE AND READ ELEMENTS DO NOT MATCH!"
              (q_write : int Queue.t)
              (q_read : int Queue.t)]
    in
    if raise_on_output_error then Or_error.iter_error ~f:Error.raise result;
    print_s ([%sexp_of: string Or_error.t] result);
    if print_waves
    then
      let open Hardcaml_waveterm_kernel in
      let display_rules =
        Display_rule.
          [ port_name_is "clock_read" ~wave_format:Bit
          ; port_name_is "clock_write" ~wave_format:Bit
          ; port_name_is ~alignment:Right "data_in" ~wave_format:Hex
          ; port_name_is ~alignment:Right "write_enable" ~wave_format:Bit
          ; port_name_is ~alignment:Right "data_out" ~wave_format:Hex
          ; port_name_is ~alignment:Right "valid" ~wave_format:Bit
          ; port_name_is ~alignment:Right "raddr_rd" ~wave_format:Hex
          ; port_name_is ~alignment:Right "waddr_wd" ~wave_format:Hex
          ; port_name_is ~alignment:Right "waddr_rd_ff_0" ~wave_format:Hex
          ; port_name_is ~alignment:Right "waddr_rd" ~wave_format:Hex
          ]
      in
      Hardcaml_waveterm.Waveform.expect waves ~display_rules ~wave_scale:1 ~display_width
  ;;

  (* The two simulators trace into different waveform representations, so the wave data
     these produce differs between them and they are tested by each instantiation of
     [Test] rather than here. *)
  let line_rate_at_even_number_clock_skew () =
    reader_writer_test
      ~print_waves:true
      ~read_clock_skew:4
      ~time_limit:35
      ~stop_writing_at:25
      ()
  ;;

  let line_rate_at_odd_number_clock_skew () =
    reader_writer_test
      ~print_waves:true
      ~read_clock_skew:3
      ~time_limit:35
      ~stop_writing_at:25
      ()
  ;;

  (* Each scenario below is a separate simulation, so it gets its own [%expect], passed in
     by the caller. The scenarios have to keep running as one sequence within a single
     test: they share the random state which generates the data written to the fifo. *)

  let tolerate_some_amount_of_glitch_with_line_rate_data
    ~expect_glitch_at_9
    ~expect_glitch_at_10
    ~expect_glitch_with_offset_clocks
    =
    reader_writer_test
      ~reader_glitch_at:(Int.Set.of_list [ 9 ])
      ~reader_glitch_length:5
      ~print_waves:true
      ~read_clock_skew:1
      ~time_limit:35
      ~stop_writing_at:25
      ();
    expect_glitch_at_9 ();
    reader_writer_test
      ~reader_glitch_at:(Int.Set.of_list [ 10 ])
      ~reader_glitch_length:5
      ~print_waves:true
      ~read_clock_skew:1
      ~time_limit:35
      ~stop_writing_at:25
      ();
    expect_glitch_at_10 ();
    (* write and read clock are offset by a fraction of a half cycle. *)
    reader_writer_test
      ~reader_glitch_at:(Int.Set.of_list [ 9 ])
      ~reader_glitch_length:1
      ~half_period:2
      ~print_waves:true
      ~read_clock_skew:1
      ~time_limit:35
      ~stop_writing_at:25
      ();
    expect_glitch_with_offset_clocks ()
  ;;

  let fails_if_glitch_for_too_long_in_line_rate_data
    ~expect_long_glitch
    ~expect_long_glitch_with_offset_clocks
    =
    reader_writer_test
      ~raise_on_output_error:false
      ~reader_glitch_at:(Int.Set.of_list [ 9 ])
      ~reader_glitch_length:6
      ~print_waves:true
      ~read_clock_skew:1
      ~stop_writing_at:25
      ~display_width:100
      ();
    expect_long_glitch ();
    reader_writer_test
      ~raise_on_output_error:false
      ~reader_glitch_at:(Int.Set.of_list [ 9 ])
      ~reader_glitch_length:12
      ~half_period:2
      ~print_waves:true
      ~read_clock_skew:1
      ~stop_writing_at:25
      ~display_width:100
      ();
    expect_long_glitch_with_offset_clocks ()
  ;;

  let appropriately_deasserts_valid_with_none_line_rate_data () =
    reader_writer_test
      ~print_waves:true
      ~read_clock_skew:1
      ~time_limit:35
      ~stop_writing_at:25
      ~probability_write_enable:0.8
      ()
  ;;
end

module%test With_four_state_logic = struct
  include Test (Hardcaml_event_driven_sim.Four_state_logic)

  let%expect_test "Line rate at even number clock skew" =
    line_rate_at_even_number_clock_skew ();
    [%expect
      {|
      (Ok "Validated that 13 elements written and read all matches!\n")
      ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
      │clock_read        ││          ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
      │                  ││──────────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
      │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
      │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
      │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────│
      │data_in           ││ 65 │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21                 │
      │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────│
      │write_enable      ││────────────────────────────────────────────────────┐               │
      │                  ││                                                    └───────────────│
      │                  ││──────────┬───────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─│
      │data_out          ││ 00       │65     │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21 │.│
      │                  ││──────────┴───────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─│
      │valid             ││              ┌───────────────────────────────────────────────────┐ │
      │                  ││──────────────┘                                                   └─│
      │                  ││──────────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─│
      │raddr_rd          ││ 0                │1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1│
      │                  ││──────────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─│
      │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────│
      │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                │
      │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────│
      │                  ││──────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────│
      │waddr_rd_ff_0     ││ 0        │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1            │
      │                  ││──────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────│
      │                  ││──────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────│
      │waddr_rd          ││ 0            │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1        │
      │                  ││──────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────│
      └──────────────────┘└────────────────────────────────────────────────────────────────────┘
      7f860a169aa5a9ff631ae0cb46a7d6f1
      |}]
  ;;

  let%expect_test "Line rate at odd number clock skew" =
    line_rate_at_odd_number_clock_skew ();
    [%expect
      {|
      (Ok "Validated that 13 elements written and read all matches!\n")
      ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
      │clock_read        ││        ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ │
      │                  ││────────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─│
      │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
      │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
      │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────│
      │data_in           ││ 65 │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21                 │
      │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────│
      │write_enable      ││────────────────────────────────────────────────────┐               │
      │                  ││                                                    └───────────────│
      │                  ││────────┬───────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───│
      │data_out          ││ 00     │65     │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21 │66 │
      │                  ││────────┴───────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───│
      │valid             ││            ┌───────────────────────────────────────────────────┐   │
      │                  ││────────────┘                                                   └───│
      │                  ││────────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───│
      │raddr_rd          ││ 0              │1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1  │
      │                  ││────────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───│
      │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────│
      │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                │
      │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────│
      │                  ││────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────│
      │waddr_rd_ff_0     ││ 0      │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1              │
      │                  ││────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────│
      │                  ││────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────│
      │waddr_rd          ││ 0          │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1          │
      │                  ││────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────│
      └──────────────────┘└────────────────────────────────────────────────────────────────────┘
      2c8c9468b36e5a44c93806dadd09b7e6
      |}]
  ;;

  let%expect_test "Tolerate some amount of glitch with line-rate data" =
    tolerate_some_amount_of_glitch_with_line_rate_data
      ~expect_glitch_at_9:(fun () ->
        [%expect
          {|
          (Ok "Validated that 13 elements written and read all matches!\n")
          ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
          │clock_read        ││    ┌─┐ ┌─┐ ┌─┐ ┌─┐           ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││────┘ └─┘ └─┘ └─┘ └───────────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────│
          │data_in           ││ 65 │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21                 │
          │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────│
          │write_enable      ││────────────────────────────────────────────────────┐               │
          │                  ││                                                    └───────────────│
          │                  ││────┬───────┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─│
          │data_out          ││ 00 │65     │0F │61           │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │.│
          │                  ││────┴───────┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─│
          │valid             ││        ┌───────────────────────────────────────────────────────────│
          │                  ││────────┘                                                           │
          │                  ││────────────┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─│
          │raddr_rd          ││ 0          │1  │3            │2  │0  │1  │3  │2  │0  │1  │3  │2  │0│
          │                  ││────────────┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─│
          │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────│
          │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                │
          │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────│
          │                  ││────┬───┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬─────────────│
          │waddr_rd_ff_0     ││ 0  │1  │3  │2  │0            │2  │0  │1  │3  │2  │0  │1            │
          │                  ││────┴───┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴─────────────│
          │                  ││────────┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬─────────│
          │waddr_rd          ││ 0      │1  │3  │2            │0  │2  │0  │1  │3  │2  │0  │1        │
          │                  ││────────┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴─────────│
          └──────────────────┘└────────────────────────────────────────────────────────────────────┘
          c4578829142920b162740e8769a4dfe7
          |}])
      ~expect_glitch_at_10:(fun () ->
        [%expect
          {|
          (Ok "Validated that 13 elements written and read all matches!\n")
          ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
          │clock_read        ││    ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌───────────┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││────┘ └─┘ └─┘ └─┘ └─┘           └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────│
          │data_in           ││ 05 │0F │31 │76 │A0 │00 │06 │3C │8F │0B │86 │EE │A1                 │
          │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────│
          │write_enable      ││────────────────────────────────────────────────────┐               │
          │                  ││                                                    └───────────────│
          │                  ││────┬───────┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬───┬─│
          │data_out          ││ 00 │05     │0F │31 │76           │A0 │00 │06 │3C │8F │0B │86 │EE │.│
          │                  ││────┴───────┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴───┴─│
          │valid             ││        ┌───────────────────────────────────────────────────────────│
          │                  ││────────┘                                                           │
          │                  ││────────────┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬───┬─│
          │raddr_rd          ││ 0          │1  │3  │2            │0  │1  │3  │2  │0  │1  │3  │2  │0│
          │                  ││────────────┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴───┴─│
          │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────│
          │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                │
          │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────│
          │                  ││────┬───┬───┬───┬───┬─────────────┬───┬───┬───┬───┬───┬─────────────│
          │waddr_rd_ff_0     ││ 0  │1  │3  │2  │0  │1            │0  │1  │3  │2  │0  │1            │
          │                  ││────┴───┴───┴───┴───┴─────────────┴───┴───┴───┴───┴───┴─────────────│
          │                  ││────────┬───┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬─────────│
          │waddr_rd          ││ 0      │1  │3  │2  │0            │1  │0  │1  │3  │2  │0  │1        │
          │                  ││────────┴───┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴─────────│
          └──────────────────┘└────────────────────────────────────────────────────────────────────┘
          cd0a70ad6f64092885f5f222b0c41f11
          |}])
      ~expect_glitch_with_offset_clocks:(fun () ->
        [%expect
          {|
          (Ok "Validated that 7 elements written and read all matches!\n")
          ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
          │clock_read        ││      ┌───┐   ┌───┐     ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───│
          │                  ││──────┘   └───┘   └─────┘   └───┘   └───┘   └───┘   └───┘   └───┘   │
          │clock_write       ││    ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   │
          │                  ││────┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───│
          │                  ││────────┬───────┬───────┬───────┬───────┬───────┬───────────────────│
          │data_in           ││ EF     │78     │EA     │2C     │9E     │08     │53                 │
          │                  ││────────┴───────┴───────┴───────┴───────┴───────┴───────────────────│
          │write_enable      ││────────────────────────────────────────────────────────┐           │
          │                  ││                                                        └───────────│
          │                  ││──────┬─────────────────┬───────┬───────┬───────┬───────┬───────┬───│
          │data_out          ││ 00   │EF               │78     │EA     │2C     │9E     │08     │53 │
          │                  ││──────┴─────────────────┴───────┴───────┴───────┴───────┴───────┴───│
          │valid             ││              ┌─────────────────────────────────────────────────────│
          │                  ││──────────────┘                                                     │
          │                  ││────────────────────────┬───────┬───────┬───────┬───────┬───────┬───│
          │raddr_rd          ││ 0                      │1      │3      │2      │0      │1      │3  │
          │                  ││────────────────────────┴───────┴───────┴───────┴───────┴───────┴───│
          │                  ││────┬───────┬───────┬───────┬───────┬───────┬───────┬───────────────│
          │waddr_wd          ││ 0  │1      │3      │2      │0      │1      │3      │2              │
          │                  ││────┴───────┴───────┴───────┴───────┴───────┴───────┴───────────────│
          │                  ││──────┬───────┬─────────┬───────┬───────┬───────┬───────┬───────────│
          │waddr_rd_ff_0     ││ 0    │1      │3        │2      │0      │1      │3      │2          │
          │                  ││──────┴───────┴─────────┴───────┴───────┴───────┴───────┴───────────│
          │                  ││──────────────┬─────────┬───────┬───────┬───────┬───────┬───────┬───│
          │waddr_rd          ││ 0            │1        │3      │2      │0      │1      │3      │2  │
          │                  ││──────────────┴─────────┴───────┴───────┴───────┴───────┴───────┴───│
          └──────────────────┘└────────────────────────────────────────────────────────────────────┘
          da2199b61a7d39db421efa7aa2b859b5
          |}])
  ;;

  let%expect_test "Fails if glitch for too long in line-rate data" =
    fails_if_glitch_for_too_long_in_line_rate_data
      ~expect_long_glitch:(fun () ->
        [%expect
          {|
          (Error
           ("WRITE AND READ ELEMENTS DO NOT MATCH!"
            (q_write (101 15 97 140 42 63 160 200 178 102 2 92 33))
            (q_read (101 15 97 200 178 102 2 92 33))))
          ┌Signals───────────┐┌Waves─────────────────────────────────────────────────────────────────────────┐
          │clock_read        ││    ┌─┐ ┌─┐ ┌─┐ ┌─┐             ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││────┘ └─┘ └─┘ └─┘ └─────────────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ │
          │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─│
          │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────────────────│
          │data_in           ││ 65 │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21                           │
          │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────────────────│
          │write_enable      ││────────────────────────────────────────────────────┐                         │
          │                  ││                                                    └─────────────────────────│
          │                  ││────┬───────┬───┬───────────────┬───┬───────┬───┬───┬───┬───┬─────────────────│
          │data_out          ││ 00 │65     │0F │61             │C8 │B2     │66 │02 │5C │21 │66               │
          │                  ││────┴───────┴───┴───────────────┴───┴───────┴───┴───┴───┴───┴─────────────────│
          │valid             ││        ┌───────────────────────────┐   ┌───────────────────┐                 │
          │                  ││────────┘                           └───┘                   └─────────────────│
          │                  ││────────────┬───┬───────────────┬───┬───────┬───┬───┬───┬───┬─────────────────│
          │raddr_rd          ││ 0          │1  │3              │2  │0      │1  │3  │2  │0  │1                │
          │                  ││────────────┴───┴───────────────┴───┴───────┴───┴───┴───┴───┴─────────────────│
          │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────────────│
          │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                          │
          │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────────────│
          │                  ││────┬───┬───┬───┬───────────────────┬───┬───┬───┬───┬─────────────────────────│
          │waddr_rd_ff_0     ││ 0  │1  │3  │2  │0                  │1  │3  │2  │0  │1                        │
          │                  ││────┴───┴───┴───┴───────────────────┴───┴───┴───┴───┴─────────────────────────│
          │                  ││────────┬───┬───┬───────────────┬───────┬───┬───┬───┬───┬─────────────────────│
          │waddr_rd          ││ 0      │1  │3  │2              │0      │1  │3  │2  │0  │1                    │
          │                  ││────────┴───┴───┴───────────────┴───────┴───┴───┴───┴───┴─────────────────────│
          └──────────────────┘└──────────────────────────────────────────────────────────────────────────────┘
          ab9ea655a6cb79ba8a4b02ebff756f14
          |}])
      ~expect_long_glitch_with_offset_clocks:(fun () ->
        [%expect
          {|
          (Error
           ("WRITE AND READ ELEMENTS DO NOT MATCH!" (q_write (5 15 49 118 160 0 6))
            (q_read (5 0 6))))
          ┌Signals───────────┐┌Waves─────────────────────────────────────────────────────────────────────────┐
          │clock_read        ││      ┌───┐   ┌───┐                           ┌───┐   ┌───┐   ┌───┐   ┌───┐   │
          │                  ││──────┘   └───┘   └───────────────────────────┘   └───┘   └───┘   └───┘   └───│
          │clock_write       ││    ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌─│
          │                  ││────┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘ │
          │                  ││────────┬───────┬───────┬───────┬───────┬───────┬─────────────────────────────│
          │data_in           ││ 05     │0F     │31     │76     │A0     │00     │06                           │
          │                  ││────────┴───────┴───────┴───────┴───────┴───────┴─────────────────────────────│
          │write_enable      ││────────────────────────────────────────────────────────┐                     │
          │                  ││                                                        └─────────────────────│
          │                  ││──────┬───────────────────────────────────────┬───────┬───────────────┬───────│
          │data_out          ││ 00   │05                                     │00     │06             │76     │
          │                  ││──────┴───────────────────────────────────────┴───────┴───────────────┴───────│
          │valid             ││              ┌───────────────────────────────────────┐       ┌───────┐       │
          │                  ││──────────────┘                                       └───────┘       └───────│
          │                  ││──────────────────────────────────────────────┬───────┬───────────────┬───────│
          │raddr_rd          ││ 0                                            │1      │3              │2      │
          │                  ││──────────────────────────────────────────────┴───────┴───────────────┴───────│
          │                  ││────┬───────┬───────┬───────┬───────┬───────┬───────┬─────────────────────────│
          │waddr_wd          ││ 0  │1      │3      │2      │0      │1      │3      │2                        │
          │                  ││────┴───────┴───────┴───────┴───────┴───────┴───────┴─────────────────────────│
          │                  ││──────┬───────┬───────────────────────────────────────┬───────────────────────│
          │waddr_rd_ff_0     ││ 0    │1      │3                                      │2                      │
          │                  ││──────┴───────┴───────────────────────────────────────┴───────────────────────│
          │                  ││──────────────┬───────────────────────────────┬───────────────┬───────────────│
          │waddr_rd          ││ 0            │1                              │3              │2              │
          │                  ││──────────────┴───────────────────────────────┴───────────────┴───────────────│
          └──────────────────┘└──────────────────────────────────────────────────────────────────────────────┘
          5a4321a9ce101c5e4bb4b0eed8de003d
          |}])
  ;;

  let%expect_test "Appropriately deasserts [valid] with none line-rate data" =
    appropriately_deasserts_valid_with_none_line_rate_data ();
    [%expect
      {|
      (Ok "Validated that 9 elements written and read all matches!\n")
      ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
      │clock_read        ││    ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ │
      │                  ││────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─│
      │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
      │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
      │                  ││────┬───┬───────────┬───┬───┬───┬───┬───────────┬───────────────────│
      │data_in           ││ 65 │0F │61         │3D │62 │6F │68 │31         │E9                 │
      │                  ││────┴───┴───────────┴───┴───┴───┴───┴───────────┴───────────────────│
      │write_enable      ││────────────┐       ┌───────────────────┐       ┌───┐               │
      │                  ││            └───────┘                   └───────┘   └───────────────│
      │                  ││────┬───────┬───┬───┬───┬───────┬───┬───┬───┬───┬───┬───────┬───────│
      │data_out          ││ 00 │65     │0F │61 │XX │3D     │62 │6F │68 │31 │62 │E9     │6F     │
      │                  ││────┴───────┴───┴───┴───┴───────┴───┴───┴───┴───┴───┴───────┴───────│
      │valid             ││        ┌───────────┐       ┌───────────────────┐       ┌───┐       │
      │                  ││────────┘           └───────┘                   └───────┘   └───────│
      │                  ││────────────┬───┬───┬───────────┬───┬───┬───┬───┬───────────┬───────│
      │raddr_rd          ││ 0          │1  │3  │2          │0  │1  │3  │2  │0          │1      │
      │                  ││────────────┴───┴───┴───────────┴───┴───┴───┴───┴───────────┴───────│
      │                  ││──┬───┬───┬───────────┬───┬───┬───┬───┬───────────┬─────────────────│
      │waddr_wd          ││ 0│1  │3  │2          │0  │1  │3  │2  │0          │1                │
      │                  ││──┴───┴───┴───────────┴───┴───┴───┴───┴───────────┴─────────────────│
      │                  ││────┬───┬───┬───────────┬───┬───┬───┬───┬───────────┬───────────────│
      │waddr_rd_ff_0     ││ 0  │1  │3  │2          │0  │1  │3  │2  │0          │1              │
      │                  ││────┴───┴───┴───────────┴───┴───┴───┴───┴───────────┴───────────────│
      │                  ││────────┬───┬───┬───────────┬───┬───┬───┬───┬───────────┬───────────│
      │waddr_rd          ││ 0      │1  │3  │2          │0  │1  │3  │2  │0          │1          │
      │                  ││────────┴───┴───┴───────────┴───┴───┴───┴───┴───────────┴───────────│
      └──────────────────┘└────────────────────────────────────────────────────────────────────┘
      20867b63eb9c32a0ebae08db200e2407
      |}]
  ;;
end

module%test With_two_state_logic = struct
  include Test (Hardcaml_event_driven_sim.Two_state_logic)

  let%expect_test "Line rate at even number clock skew" =
    line_rate_at_even_number_clock_skew ();
    [%expect
      {|
      (Ok "Validated that 13 elements written and read all matches!\n")
      ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
      │clock_read        ││          ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
      │                  ││──────────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
      │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
      │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
      │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────│
      │data_in           ││ 65 │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21                 │
      │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────│
      │write_enable      ││────────────────────────────────────────────────────┐               │
      │                  ││                                                    └───────────────│
      │                  ││──────────┬───────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─│
      │data_out          ││ 00       │65     │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21 │.│
      │                  ││──────────┴───────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─│
      │valid             ││              ┌───────────────────────────────────────────────────┐ │
      │                  ││──────────────┘                                                   └─│
      │                  ││──────────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─│
      │raddr_rd          ││ 0                │1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1│
      │                  ││──────────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─│
      │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────│
      │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                │
      │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────│
      │                  ││──────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────│
      │waddr_rd_ff_0     ││ 0        │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1            │
      │                  ││──────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────│
      │                  ││──────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────│
      │waddr_rd          ││ 0            │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1        │
      │                  ││──────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────│
      └──────────────────┘└────────────────────────────────────────────────────────────────────┘
      97d02b469e50e8bc8163daf3a5d7cbcf
      |}]
  ;;

  let%expect_test "Line rate at odd number clock skew" =
    line_rate_at_odd_number_clock_skew ();
    [%expect
      {|
      (Ok "Validated that 13 elements written and read all matches!\n")
      ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
      │clock_read        ││        ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ │
      │                  ││────────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─│
      │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
      │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
      │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────│
      │data_in           ││ 65 │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21                 │
      │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────│
      │write_enable      ││────────────────────────────────────────────────────┐               │
      │                  ││                                                    └───────────────│
      │                  ││────────┬───────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───│
      │data_out          ││ 00     │65     │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21 │66 │
      │                  ││────────┴───────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───│
      │valid             ││            ┌───────────────────────────────────────────────────┐   │
      │                  ││────────────┘                                                   └───│
      │                  ││────────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───│
      │raddr_rd          ││ 0              │1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1  │
      │                  ││────────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───│
      │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────│
      │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                │
      │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────│
      │                  ││────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────│
      │waddr_rd_ff_0     ││ 0      │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1              │
      │                  ││────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────│
      │                  ││────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────│
      │waddr_rd          ││ 0          │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1          │
      │                  ││────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────│
      └──────────────────┘└────────────────────────────────────────────────────────────────────┘
      d83e27836c7dc7d92afe78cdc59de21f
      |}]
  ;;

  let%expect_test "Tolerate some amount of glitch with line-rate data" =
    tolerate_some_amount_of_glitch_with_line_rate_data
      ~expect_glitch_at_9:(fun () ->
        [%expect
          {|
          (Ok "Validated that 13 elements written and read all matches!\n")
          ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
          │clock_read        ││    ┌─┐ ┌─┐ ┌─┐ ┌─┐           ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││────┘ └─┘ └─┘ └─┘ └───────────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────│
          │data_in           ││ 65 │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21                 │
          │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────│
          │write_enable      ││────────────────────────────────────────────────────┐               │
          │                  ││                                                    └───────────────│
          │                  ││────┬───────┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─│
          │data_out          ││ 00 │65     │0F │61           │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │.│
          │                  ││────┴───────┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─│
          │valid             ││        ┌───────────────────────────────────────────────────────────│
          │                  ││────────┘                                                           │
          │                  ││────────────┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─│
          │raddr_rd          ││ 0          │1  │3            │2  │0  │1  │3  │2  │0  │1  │3  │2  │0│
          │                  ││────────────┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─│
          │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────│
          │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                │
          │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────│
          │                  ││────┬───┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬─────────────│
          │waddr_rd_ff_0     ││ 0  │1  │3  │2  │0            │2  │0  │1  │3  │2  │0  │1            │
          │                  ││────┴───┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴─────────────│
          │                  ││────────┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬─────────│
          │waddr_rd          ││ 0      │1  │3  │2            │0  │2  │0  │1  │3  │2  │0  │1        │
          │                  ││────────┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴─────────│
          └──────────────────┘└────────────────────────────────────────────────────────────────────┘
          776b5828096bfcd5079ed559b5c6ab7b
          |}])
      ~expect_glitch_at_10:(fun () ->
        [%expect
          {|
          (Ok "Validated that 13 elements written and read all matches!\n")
          ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
          │clock_read        ││    ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌───────────┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││────┘ └─┘ └─┘ └─┘ └─┘           └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────│
          │data_in           ││ 05 │0F │31 │76 │A0 │00 │06 │3C │8F │0B │86 │EE │A1                 │
          │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────│
          │write_enable      ││────────────────────────────────────────────────────┐               │
          │                  ││                                                    └───────────────│
          │                  ││────┬───────┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬───┬─│
          │data_out          ││ 00 │05     │0F │31 │76           │A0 │00 │06 │3C │8F │0B │86 │EE │.│
          │                  ││────┴───────┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴───┴─│
          │valid             ││        ┌───────────────────────────────────────────────────────────│
          │                  ││────────┘                                                           │
          │                  ││────────────┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬───┬───┬─│
          │raddr_rd          ││ 0          │1  │3  │2            │0  │1  │3  │2  │0  │1  │3  │2  │0│
          │                  ││────────────┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴───┴───┴─│
          │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────│
          │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                │
          │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────│
          │                  ││────┬───┬───┬───┬───┬─────────────┬───┬───┬───┬───┬───┬─────────────│
          │waddr_rd_ff_0     ││ 0  │1  │3  │2  │0  │1            │0  │1  │3  │2  │0  │1            │
          │                  ││────┴───┴───┴───┴───┴─────────────┴───┴───┴───┴───┴───┴─────────────│
          │                  ││────────┬───┬───┬───┬─────────────┬───┬───┬───┬───┬───┬───┬─────────│
          │waddr_rd          ││ 0      │1  │3  │2  │0            │1  │0  │1  │3  │2  │0  │1        │
          │                  ││────────┴───┴───┴───┴─────────────┴───┴───┴───┴───┴───┴───┴─────────│
          └──────────────────┘└────────────────────────────────────────────────────────────────────┘
          bbd986e1b40b98b453805eb0cab33abb
          |}])
      ~expect_glitch_with_offset_clocks:(fun () ->
        [%expect
          {|
          (Ok "Validated that 7 elements written and read all matches!\n")
          ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
          │clock_read        ││      ┌───┐   ┌───┐     ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───│
          │                  ││──────┘   └───┘   └─────┘   └───┘   └───┘   └───┘   └───┘   └───┘   │
          │clock_write       ││    ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   │
          │                  ││────┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───│
          │                  ││────────┬───────┬───────┬───────┬───────┬───────┬───────────────────│
          │data_in           ││ EF     │78     │EA     │2C     │9E     │08     │53                 │
          │                  ││────────┴───────┴───────┴───────┴───────┴───────┴───────────────────│
          │write_enable      ││────────────────────────────────────────────────────────┐           │
          │                  ││                                                        └───────────│
          │                  ││──────┬─────────────────┬───────┬───────┬───────┬───────┬───────┬───│
          │data_out          ││ 00   │EF               │78     │EA     │2C     │9E     │08     │53 │
          │                  ││──────┴─────────────────┴───────┴───────┴───────┴───────┴───────┴───│
          │valid             ││              ┌─────────────────────────────────────────────────────│
          │                  ││──────────────┘                                                     │
          │                  ││────────────────────────┬───────┬───────┬───────┬───────┬───────┬───│
          │raddr_rd          ││ 0                      │1      │3      │2      │0      │1      │3  │
          │                  ││────────────────────────┴───────┴───────┴───────┴───────┴───────┴───│
          │                  ││────┬───────┬───────┬───────┬───────┬───────┬───────┬───────────────│
          │waddr_wd          ││ 0  │1      │3      │2      │0      │1      │3      │2              │
          │                  ││────┴───────┴───────┴───────┴───────┴───────┴───────┴───────────────│
          │                  ││──────┬───────┬─────────┬───────┬───────┬───────┬───────┬───────────│
          │waddr_rd_ff_0     ││ 0    │1      │3        │2      │0      │1      │3      │2          │
          │                  ││──────┴───────┴─────────┴───────┴───────┴───────┴───────┴───────────│
          │                  ││──────────────┬─────────┬───────┬───────┬───────┬───────┬───────┬───│
          │waddr_rd          ││ 0            │1        │3      │2      │0      │1      │3      │2  │
          │                  ││──────────────┴─────────┴───────┴───────┴───────┴───────┴───────┴───│
          └──────────────────┘└────────────────────────────────────────────────────────────────────┘
          de30c36d1c58456a2a5ea0f94fd788b9
          |}])
  ;;

  let%expect_test "Fails if glitch for too long in line-rate data" =
    fails_if_glitch_for_too_long_in_line_rate_data
      ~expect_long_glitch:(fun () ->
        [%expect
          {|
          (Error
           ("WRITE AND READ ELEMENTS DO NOT MATCH!"
            (q_write (101 15 97 140 42 63 160 200 178 102 2 92 33))
            (q_read (101 15 97 200 178 102 2 92 33))))
          ┌Signals───────────┐┌Waves─────────────────────────────────────────────────────────────────────────┐
          │clock_read        ││    ┌─┐ ┌─┐ ┌─┐ ┌─┐             ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
          │                  ││────┘ └─┘ └─┘ └─┘ └─────────────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
          │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ │
          │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─│
          │                  ││────┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬─────────────────────────────│
          │data_in           ││ 65 │0F │61 │8C │2A │3F │A0 │C8 │B2 │66 │02 │5C │21                           │
          │                  ││────┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴─────────────────────────────│
          │write_enable      ││────────────────────────────────────────────────────┐                         │
          │                  ││                                                    └─────────────────────────│
          │                  ││────┬───────┬───┬───────────────┬───┬───────┬───┬───┬───┬───┬─────────────────│
          │data_out          ││ 00 │65     │0F │61             │C8 │B2     │66 │02 │5C │21 │66               │
          │                  ││────┴───────┴───┴───────────────┴───┴───────┴───┴───┴───┴───┴─────────────────│
          │valid             ││        ┌───────────────────────────┐   ┌───────────────────┐                 │
          │                  ││────────┘                           └───┘                   └─────────────────│
          │                  ││────────────┬───┬───────────────┬───┬───────┬───┬───┬───┬───┬─────────────────│
          │raddr_rd          ││ 0          │1  │3              │2  │0      │1  │3  │2  │0  │1                │
          │                  ││────────────┴───┴───────────────┴───┴───────┴───┴───┴───┴───┴─────────────────│
          │                  ││──┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───┬───────────────────────────│
          │waddr_wd          ││ 0│1  │3  │2  │0  │1  │3  │2  │0  │1  │3  │2  │0  │1                          │
          │                  ││──┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───┴───────────────────────────│
          │                  ││────┬───┬───┬───┬───────────────────┬───┬───┬───┬───┬─────────────────────────│
          │waddr_rd_ff_0     ││ 0  │1  │3  │2  │0                  │1  │3  │2  │0  │1                        │
          │                  ││────┴───┴───┴───┴───────────────────┴───┴───┴───┴───┴─────────────────────────│
          │                  ││────────┬───┬───┬───────────────┬───────┬───┬───┬───┬───┬─────────────────────│
          │waddr_rd          ││ 0      │1  │3  │2              │0      │1  │3  │2  │0  │1                    │
          │                  ││────────┴───┴───┴───────────────┴───────┴───┴───┴───┴───┴─────────────────────│
          └──────────────────┘└──────────────────────────────────────────────────────────────────────────────┘
          fabddc3d8883bc36ef0d2231e10a4337
          |}])
      ~expect_long_glitch_with_offset_clocks:(fun () ->
        [%expect
          {|
          (Error
           ("WRITE AND READ ELEMENTS DO NOT MATCH!" (q_write (5 15 49 118 160 0 6))
            (q_read (5 0 6))))
          ┌Signals───────────┐┌Waves─────────────────────────────────────────────────────────────────────────┐
          │clock_read        ││      ┌───┐   ┌───┐                           ┌───┐   ┌───┐   ┌───┐   ┌───┐   │
          │                  ││──────┘   └───┘   └───────────────────────────┘   └───┘   └───┘   └───┘   └───│
          │clock_write       ││    ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌───┐   ┌─│
          │                  ││────┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘   └───┘ │
          │                  ││────────┬───────┬───────┬───────┬───────┬───────┬─────────────────────────────│
          │data_in           ││ 05     │0F     │31     │76     │A0     │00     │06                           │
          │                  ││────────┴───────┴───────┴───────┴───────┴───────┴─────────────────────────────│
          │write_enable      ││────────────────────────────────────────────────────────┐                     │
          │                  ││                                                        └─────────────────────│
          │                  ││──────┬───────────────────────────────────────┬───────┬───────────────┬───────│
          │data_out          ││ 00   │05                                     │00     │06             │76     │
          │                  ││──────┴───────────────────────────────────────┴───────┴───────────────┴───────│
          │valid             ││              ┌───────────────────────────────────────┐       ┌───────┐       │
          │                  ││──────────────┘                                       └───────┘       └───────│
          │                  ││──────────────────────────────────────────────┬───────┬───────────────┬───────│
          │raddr_rd          ││ 0                                            │1      │3              │2      │
          │                  ││──────────────────────────────────────────────┴───────┴───────────────┴───────│
          │                  ││────┬───────┬───────┬───────┬───────┬───────┬───────┬─────────────────────────│
          │waddr_wd          ││ 0  │1      │3      │2      │0      │1      │3      │2                        │
          │                  ││────┴───────┴───────┴───────┴───────┴───────┴───────┴─────────────────────────│
          │                  ││──────┬───────┬───────────────────────────────────────┬───────────────────────│
          │waddr_rd_ff_0     ││ 0    │1      │3                                      │2                      │
          │                  ││──────┴───────┴───────────────────────────────────────┴───────────────────────│
          │                  ││──────────────┬───────────────────────────────┬───────────────┬───────────────│
          │waddr_rd          ││ 0            │1                              │3              │2              │
          │                  ││──────────────┴───────────────────────────────┴───────────────┴───────────────│
          └──────────────────┘└──────────────────────────────────────────────────────────────────────────────┘
          c3fbdf7b4906f8afe834289a9256cc6d
          |}])
  ;;

  let%expect_test "Appropriately deasserts [valid] with none line-rate data" =
    appropriately_deasserts_valid_with_none_line_rate_data ();
    [%expect
      {|
      (Ok "Validated that 9 elements written and read all matches!\n")
      ┌Signals───────────┐┌Waves───────────────────────────────────────────────────────────────┐
      │clock_read        ││    ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ │
      │                  ││────┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─│
      │clock_write       ││  ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─┐ ┌─│
      │                  ││──┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ └─┘ │
      │                  ││────┬───┬───────────┬───┬───┬───┬───┬───────────┬───────────────────│
      │data_in           ││ 65 │0F │61         │3D │62 │6F │68 │31         │E9                 │
      │                  ││────┴───┴───────────┴───┴───┴───┴───┴───────────┴───────────────────│
      │write_enable      ││────────────┐       ┌───────────────────┐       ┌───┐               │
      │                  ││            └───────┘                   └───────┘   └───────────────│
      │                  ││────┬───────┬───┬───┬───┬───────┬───┬───┬───┬───┬───┬───────┬───────│
      │data_out          ││ 00 │65     │0F │61 │00 │3D     │62 │6F │68 │31 │62 │E9     │6F     │
      │                  ││────┴───────┴───┴───┴───┴───────┴───┴───┴───┴───┴───┴───────┴───────│
      │valid             ││        ┌───────────┐       ┌───────────────────┐       ┌───┐       │
      │                  ││────────┘           └───────┘                   └───────┘   └───────│
      │                  ││────────────┬───┬───┬───────────┬───┬───┬───┬───┬───────────┬───────│
      │raddr_rd          ││ 0          │1  │3  │2          │0  │1  │3  │2  │0          │1      │
      │                  ││────────────┴───┴───┴───────────┴───┴───┴───┴───┴───────────┴───────│
      │                  ││──┬───┬───┬───────────┬───┬───┬───┬───┬───────────┬─────────────────│
      │waddr_wd          ││ 0│1  │3  │2          │0  │1  │3  │2  │0          │1                │
      │                  ││──┴───┴───┴───────────┴───┴───┴───┴───┴───────────┴─────────────────│
      │                  ││────┬───┬───┬───────────┬───┬───┬───┬───┬───────────┬───────────────│
      │waddr_rd_ff_0     ││ 0  │1  │3  │2          │0  │1  │3  │2  │0          │1              │
      │                  ││────┴───┴───┴───────────┴───┴───┴───┴───┴───────────┴───────────────│
      │                  ││────────┬───┬───┬───────────┬───┬───┬───┬───┬───────────┬───────────│
      │waddr_rd          ││ 0      │1  │3  │2          │0  │1  │3  │2  │0          │1          │
      │                  ││────────┴───┴───┴───────────┴───┴───┴───┴───┴───────────┴───────────│
      └──────────────────┘└────────────────────────────────────────────────────────────────────┘
      34fbf142304b6c1eea6520e0699d96b1
      |}]
  ;;
end
