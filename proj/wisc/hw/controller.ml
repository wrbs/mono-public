open! Core
open! Hardcaml
open! Signal
open! Wisc

module Trace = struct
  type 'a t =
    { pc : 'a [@bits 16]
    ; r1 : 'a [@bits 16]
    ; r2 : 'a [@bits 16]
    ; r3 : 'a [@bits 16]
    ; r4 : 'a [@bits 16]
    ; r5 : 'a [@bits 16]
    ; r6 : 'a [@bits 16]
    ; r7 : 'a [@bits 16]
    ; r8 : 'a [@bits 16]
    ; r9 : 'a [@bits 16]
    ; ra : 'a [@bits 16]
    ; rb : 'a [@bits 16]
    ; rc : 'a [@bits 16]
    ; rd : 'a [@bits 16]
    ; re : 'a [@bits 16]
    }
  [@@deriving hardcaml]

  let num_bytes = sum_of_port_widths / 8

  let of_cpu (cpu : Signal.t Cpu.O.t) =
    let pc = cpu.pc in
    let%tydi { r1; r2; r3; r4; r5; r6; r7; r8; r9; ra; rb; rc; rd; re } = cpu.registers in
    { pc; r1; r2; r3; r4; r5; r6; r7; r8; r9; ra; rb; rc; rd; re }
  ;;

  let get_field t ~idx =
    mux
      idx
      (List.concat_map (to_list t) ~f:(fun v ->
         let hi, lo = split_in_half_msb v in
         [ hi; lo ]))
  ;;
end

module Cpu_controller = struct
  module I = struct
    type 'a t =
      { clocking : 'a Clocking.t
      ; response : 'a Mem.Response.t
      ; pause : 'a
      ; play : 'a
      ; step : 'a
      ; temp_pause : 'a
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { request : 'a Mem.Request.t
      ; trace : 'a Trace.t
      ; step_complete : 'a
      }
    [@@deriving hardcaml]
  end

  module State = struct
    type t =
      | Pause
      | Play
      | Step
    [@@deriving compare ~localize, enumerate, sexp_of]
  end

  let create =
    let module H = Hierarchy.In_scope (I) (O) in
    fun scope ->
      H.hierarchical ~name:"cpu_controller" ~scope
      @@ fun scope i ->
      let open Always in
      let reg_spec = Clocking.to_spec i.clocking in
      let%hw.State_machine state = State_machine.create (module State) reg_spec in
      let%hw_var playing = Variable.wire ~default:gnd () in
      let%hw_var cpu_enable = Variable.wire ~default:gnd () in
      let step_complete = Variable.wire ~default:gnd () in
      let%hw new_io_requested = wire 1 in
      (* a request has been issued and its response hasn't arrived yet *)
      let%hw waiting =
        reg_fb reg_spec ~width:1 ~f:(fun waiting ->
          waiting &: ~:(i.response.ready) |: new_io_requested)
      in
      let%hw got_response = waiting &: i.response.ready in
      (* The CPU expects the response the cycle it's enabled after a request: pass it
         straight through if it's arriving now, otherwise (we were paused) use the held
         copy. *)
      let%hw held_data = reg reg_spec i.response.data ~enable:got_response in
      let%hw data = mux2 got_response i.response.data held_data in
      let ready_for_next = ~:(waiting &: ~:(i.response.ready)) in
      let cpu =
        Cpu.hierachichal
          scope
          { clocking = i.clocking
          ; response = { data; ready = cpu_enable.value }
          ; init_pc = zero 16
          }
      in
      assign new_io_requested (cpu_enable.value &: cpu.request.enable);
      compile
        [ state.switch
            [ Pause, []
            ; Play, [ playing <-- vdd ]
            ; ( Step
              , [ playing <-- vdd
                ; when_
                    (cpu_enable.value &: cpu.at_instr_start)
                    [ state.set_next Pause; step_complete <-- vdd ]
                ] )
            ]
        ; when_ i.play [ playing <-- vdd; state.set_next Play ]
        ; when_ i.pause [ playing <-- gnd; state.set_next Pause ]
        ; when_
            i.step
            [ playing <-- vdd
            ; if_
                cpu_enable.value
                [ if_ cpu.at_instr_start [ state.set_next Pause; step_complete <-- vdd ]
                  @@ else_ [ state.set_next Step ]
                ]
              @@ else_ [ state.set_next Step ]
            ]
        ; when_ i.temp_pause [ playing <-- gnd ]
        ; when_ (playing.value &: ready_for_next) [ cpu_enable <-- vdd ]
        ];
      { request =
          { cpu.request with
            enable = new_io_requested |: (waiting &: ~:(i.response.ready))
          }
      ; trace = Trace.of_cpu cpu
      ; step_complete = step_complete.value
      }
  ;;
end

module IO_controller = struct
  module Command = struct
    module Kind = struct
      type t =
        | Write
        | Dump
        | Run
        | Break
        | Step
        | Trace
        | Invalid
      [@@deriving compare ~localize, enumerate, sexp_of]

      let of_char : Uart_conventions.Command_char.t -> t = function
        | Write -> Write
        | Dump -> Dump
        | Run -> Run
        | Break -> Break
        | Step -> Step
        | Trace -> Trace
      ;;
    end

    module Kind_binary = struct
      include Enum.Make_binary (Kind)

      let of_byte byte =
        let case x = Of_signal.of_enum x |> Of_signal.pack in
        let valid_cases =
          let%map.List c = Uart_conventions.Command_char.all in
          of_char (Uart_conventions.Command_char.to_char c), case (Kind.of_char c)
        in
        cases byte ~default:(case Invalid) valid_cases |> Of_signal.unpack
      ;;
    end

    type 'a t =
      { kind : 'a Kind_binary.t
      ; io_complete : 'a
      ; ack_message : 'a [@bits 8]
      ; addr : 'a [@bits 16]
      ; data : 'a [@bits 16]
      }
    [@@deriving hardcaml]
  end

  module Command_parser = struct
    module I = struct
      type 'a t =
        { clocking : 'a Clocking.t
        ; from_host : 'a Uart.t
        ; consume : 'a
        }
      [@@deriving hardcaml]
    end

    module O = struct
      type 'a t =
        { valid : 'a
        ; ready : 'a
        ; command : 'a Command.t
        }
      [@@deriving hardcaml]
    end

    module State = struct
      type t =
        | Idle
        | Write_addr
        | Write_len
        | Write_data
        | Dump_addr
        | Dump_len
        | Dumping
        | Error
      [@@deriving compare ~localize, enumerate, sexp_of]
    end

    let create0 scope (i : _ I.t) : _ O.t =
      let open Always in
      let reg_spec = Clocking.to_spec i.clocking in
      let%hw.State_machine state = State_machine.create (module State) reg_spec in
      let ready_for_input = Variable.wire ~default:gnd () in
      let command_valid = Variable.wire ~default:gnd () in
      let%hw.Command.Kind_binary.Of_always command_kind =
        Command.Kind_binary.Of_always.wire zero
      in
      let addr = Variable.reg ~width:16 reg_spec in
      let io_complete = Variable.wire ~default:gnd () in
      let%hw_var command_id = Variable.reg ~width:7 reg_spec in
      let ack_message = vdd @: command_id.value in
      let%hw_var buffer = Variable.reg ~width:8 reg_spec in
      let%hw_var limit = Variable.reg ~width:16 reg_spec in
      let parsed_command = Command.Kind_binary.of_byte i.from_host.data in
      let%hw_var partial = Variable.reg ~width:1 reg_spec in
      let%hw u16_in = buffer.value @: i.from_host.data in
      (* always helpers *)
      let consume = ready_for_input <-- vdd in
      let read_u16 then_ =
        proc
          [ when_
              i.from_host.valid
              [ if_ partial.value then_
                @@ else_ [ consume; buffer <-- i.from_host.data; partial <-- vdd ]
              ]
          ]
      in
      (* consume the second byte of a u16 read by [read_u16] *)
      let consume_u16 = proc [ consume; partial <-- gnd ] in
      let valid_command x =
        proc
          [ command_valid <-- vdd; Command.Kind_binary.Of_always.assign command_kind x ]
      in
      let valid_command' x = valid_command (Command.Kind_binary.Of_signal.of_enum x) in
      let no_arg =
        proc
          [ valid_command parsed_command; when_ i.consume [ consume; incr command_id ] ]
      in
      let arg_command_finished command =
        proc
          [ valid_command' command
          ; io_complete <-- vdd
          ; when_ i.consume [ incr command_id; state.set_next Idle ]
          ]
      in
      compile
        [ state.switch
            [ ( Idle
              , [ when_
                    i.from_host.valid
                    [ Command.Kind_binary.Of_always.match_
                        parsed_command
                        [ Write, [ consume; state.set_next Write_addr ]
                        ; Dump, [ consume; state.set_next Dump_addr ]
                        ; Run, [ no_arg ]
                        ; Break, [ no_arg ]
                        ; Step, [ no_arg ]
                        ; Trace, [ no_arg ]
                        ; Invalid, [ state.set_next Error ]
                        ]
                    ]
                ] )
            ; ( Write_addr
              , [ read_u16 [ addr <-- u16_in; consume_u16; state.set_next Write_len ] ] )
            ; ( Write_len
              , [ read_u16
                    [ limit <-- addr.value +: u16_in
                    ; consume_u16
                    ; state.set_next Write_data
                    ]
                ] )
            ; ( Write_data
              , [ if_ (addr.value ==: limit.value) [ arg_command_finished Write ]
                  @@ else_
                       [ read_u16
                           [ valid_command' Write
                           ; when_ i.consume [ consume_u16; incr addr ]
                           ]
                       ]
                ] )
            ; ( Dump_addr
              , [ read_u16 [ addr <-- u16_in; consume_u16; state.set_next Dump_len ] ] )
            ; ( Dump_len
              , [ read_u16
                    [ limit <-- addr.value +: u16_in
                    ; consume_u16
                    ; state.set_next Dumping
                    ]
                ] )
            ; ( Dumping
              , [ (* technically one cycle slower than it could be but :shrug:

                     (as in we could probably fold this all into the prev state as we
                     don't actually need to load) *)
                  if_ (addr.value ==: limit.value) [ arg_command_finished Dump ]
                  @@ else_ [ valid_command' Dump; when_ i.consume [ incr addr ] ]
                ] )
            ; ( Error
              , [ valid_command' Invalid
                ; command_valid <-- vdd
                ; when_ i.consume [ consume ]
                ] )
            ]
        ];
      { valid = command_valid.value
      ; ready = ready_for_input.value
      ; command =
          { kind = Command.Kind_binary.Of_always.value command_kind
          ; io_complete = io_complete.value
          ; ack_message
          ; addr = addr.value
          ; data = u16_in
          }
      }
    ;;

    let create =
      let module H = Hierarchy.In_scope (I) (O) in
      fun scope ->
        H.hierarchical ~name:"command_parser" ~scope
        @@ fun scope i ->
        let open Always in
        let reg_spec = Clocking.to_spec i.clocking in
        let consume = Variable.wire ~default:gnd () in
        let inner =
          create0
            (Scope.sub_scope scope "inner")
            { clocking = i.clocking; from_host = i.from_host; consume = consume.value }
        in
        let buf = Command.Of_signal.reg reg_spec inner.command ~enable:consume.value in
        let%hw_var buf_valid = Variable.reg ~width:1 reg_spec in
        compile
          [ if_
              buf_valid.value
              [ when_
                  i.consume
                  [ if_ inner.valid [ consume <-- vdd ] @@ else_ [ buf_valid <-- gnd ] ]
              ]
            @@ else_ [ when_ inner.valid [ consume <-- vdd; buf_valid <-- vdd ] ]
          ];
        { valid = buf_valid.value; ready = inner.ready; command = buf }
    ;;
  end

  module I = struct
    type 'a t =
      { clocking : 'a Clocking.t
      ; mem_response : 'a Mem.Response.t
      ; from_host : 'a Uart.t
      ; trace : 'a Trace.t
      ; step_complete : 'a
      ; log : 'a With_valid.t [@bits 16]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { clear' : 'a
      ; mem_request : 'a Mem.Request.t
      ; to_host : 'a Uart.t
      ; log_ready : 'a
      ; play : 'a
      ; pause : 'a
      ; step : 'a
      ; temp_pause : 'a
      ; error : 'a
      }
    [@@deriving hardcaml]
  end

  let create =
    let module H = Hierarchy.In_scope (I) (O) in
    fun scope ->
      H.hierarchical ~name:"io_controller" ~scope
      @@ fun scope i ->
      let open Always in
      (* UART output / escaping *)
      let%hw_var output_data = Variable.wire ~default:(zero 8) () in
      let%hw_var output_valid = Variable.wire ~default:gnd () in
      let%hw_var escape_output = Variable.wire ~default:gnd () in
      let%hw ready_for_input = wire 1 in
      let%hw multi_byte_message = wire 1 in
      let%tydi { clear'; from_host; to_host_raw = to_host; log_ready } =
        Uart_escape_handler.create
          scope
          { clocking = i.clocking
          ; from_host_raw = i.from_host
          ; to_host =
              { data = output_data.value
              ; valid = output_valid.value
              ; ready = ready_for_input
              }
          ; escape_output = escape_output.value
          ; log = i.log
          ; multi_byte_message
          }
      in
      (* Parser *)
      let clocking = { i.clocking with clear = clear' } in
      let reg_spec = Clocking.to_spec clocking in
      let consume_command = Variable.wire ~default:gnd () in
      let parser =
        Command_parser.create
          scope
          { clocking; from_host; consume = consume_command.value }
      in
      assign ready_for_input parser.ready;
      (* Main state *)
      let count_bits = num_bits_to_represent Trace.num_bytes in
      let%hw_var count = Variable.reg reg_spec ~width:count_bits in
      assign
        multi_byte_message
        (parser.valid
         &: (Command.Kind_binary.Of_signal.is parser.command.kind Dump
             |: Command.Kind_binary.Of_signal.is parser.command.kind Trace));
      (* Output *)
      let play = Variable.wire ~default:gnd () in
      let pause = Variable.wire ~default:gnd () in
      let temp_pause = Variable.cut_through_reg reg_spec ~width:1 in
      let step = Variable.wire ~default:gnd () in
      let error = Variable.wire ~default:gnd () in
      (* Memory IO *)
      let mem_data_in = Variable.cut_through_reg reg_spec ~width:16 in
      let mem_enable = Variable.wire ~default:gnd () in
      let doing_mem_io = Variable.reg reg_spec ~width:1 in
      let mem_request : _ Mem.Request.t =
        { enable = mem_enable.value
        ; write = Command.Kind_binary.Of_signal.is parser.command.kind Write
        ; addr = parser.command.addr
        ; data = parser.command.data
        }
      in
      (* DSL *)
      let do_mem ~then_ =
        (* [mem_enable] is held only until the response arrives. *)
        proc
          [ if_
              doing_mem_io.value
              [ if_
                  i.mem_response.ready
                  [ mem_data_in <-- i.mem_response.data
                  ; doing_mem_io <-- gnd
                  ; proc then_
                  ]
                @@ else_ [ mem_enable <-- vdd ]
              ]
            @@ else_ [ doing_mem_io <-- vdd; mem_enable <-- vdd ]
          ]
      in
      let consume = consume_command <-- vdd in
      let output ?escape data ~then_ =
        let base =
          [ output_data <-- data; output_valid <-- vdd; when_ from_host.ready then_ ]
        in
        match escape with
        | Some () -> proc ((escape_output <-- vdd) :: base)
        | None -> proc base
      in
      (* Doesn't consume: commands returning data ack first, then send the data. *)
      let output_ack ~then_ = output parser.command.ack_message ~escape:() ~then_ in
      let steps l =
        switch
          count.value
          (List.map l ~f:(fun (idx, l) -> of_unsigned_int idx ~width:count_bits, l))
      in
      compile
        [ when_
            parser.valid
            [ Command.Kind_binary.Of_always.match_
                parser.command.kind
                [ ( Write
                  , [ if_
                        parser.command.io_complete
                        [ temp_pause <-- gnd; output_ack ~then_:[ consume ] ]
                      @@ else_ [ temp_pause <-- vdd; do_mem ~then_:[ consume ] ]
                    ] )
                ; ( Dump
                  , [ temp_pause <-- vdd
                    ; steps
                        [ 0, [ output_ack ~then_:[ count <--. 1 ] ]
                        ; ( 1
                          , [ if_
                                parser.command.io_complete
                                [ consume; count <--. 0; temp_pause <-- gnd ]
                              @@ else_ [ do_mem ~then_:[ count <--. 2 ] ]
                            ] )
                        ; ( 2
                          , [ output
                                (sel_top mem_data_in.value ~width:8)
                                ~then_:[ count <--. 3 ]
                            ] )
                        ; ( 3
                          , [ output
                                (sel_bottom mem_data_in.value ~width:8)
                                ~then_:[ consume; count <--. 1 ]
                            ] )
                        ]
                    ] )
                ; Run, [ output_ack ~then_:[ consume; play <-- vdd ] ]
                ; Break, [ pause <-- vdd; output_ack ~then_:[ consume ] ]
                ; ( Step
                  , [ steps
                        [ ( 0
                          , [ step <-- vdd
                            ; if_ i.step_complete [ count <--. 2 ]
                              @@ else_ [ count <--. 1 ]
                            ] )
                        ; 1, [ when_ i.step_complete [ count <--. 2 ] ]
                        ; 2, [ output_ack ~then_:[ consume; count <--. 0 ] ]
                        ]
                    ] )
                ; ( Trace
                  , [ temp_pause <-- vdd
                    ; if_ (count.value ==:. 0) [ output_ack ~then_:[ incr count ] ]
                      @@ else_
                           [ output
                               (Trace.get_field i.trace ~idx:(count.value -:. 1))
                               ~then_:
                                 [ if_
                                     (count.value ==:. Trace.num_bytes)
                                     [ consume; count <--. 0; temp_pause <-- gnd ]
                                   @@ else_ [ incr count ]
                                 ]
                           ]
                    ] )
                ; Invalid, [ error <-- vdd ]
                ]
            ]
        ];
      { clear'
      ; mem_request
      ; to_host
      ; log_ready
      ; play = play.value
      ; pause = pause.value
      ; step = step.value
      ; temp_pause = temp_pause.value
      ; error = error.value
      }
  ;;

  let hierachichal =
    let module H = Hierarchy.In_scope (I) (O) in
    fun scope input -> H.hierarchical ~scope ~name:"io_controller" create input
  ;;
end

module I = struct
  type 'a t =
    { clocking : 'a Clocking.t
    ; mem_response : 'a Mem.Response.t
    ; from_host : 'a Uart.t
    ; log : 'a With_valid.t [@bits 16]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { clear' : 'a
    ; mem_request : 'a Mem.Request.t
    ; to_host : 'a Uart.t
    ; log_ready : 'a
    ; error : 'a
    }
  [@@deriving hardcaml]
end

let create =
  let module H = Hierarchy.In_scope (I) (O) in
  fun scope ->
    H.hierarchical ~name:"controller" ~scope
    @@ fun scope i ->
    let open Always in
    (* IO controller *)
    let io_response_ready = Variable.wire ~default:gnd () in
    let trace = Trace.Of_signal.wires () in
    let%hw step_complete = wire 1 in
    let io =
      IO_controller.hierachichal
        scope
        { clocking = i.clocking
        ; mem_response = { ready = io_response_ready.value; data = i.mem_response.data }
        ; from_host = i.from_host
        ; trace
        ; step_complete
        ; log = i.log
        }
    in
    (* NOTE: custom clear for rest of circuit *)
    let clocking = { i.clocking with clear = io.clear' } in
    let reg_spec = Clocking.to_spec clocking in
    (* CPU *)
    let cpu_response_ready = Variable.wire ~default:gnd () in
    let cpu =
      Cpu_controller.create
        scope
        { clocking
        ; response = { ready = cpu_response_ready.value; data = i.mem_response.data }
        ; pause = io.pause
        ; play = io.play
        ; step = io.step
        ; temp_pause = io.temp_pause
        }
    in
    Trace.Of_signal.assign trace cpu.trace;
    assign step_complete cpu.step_complete;
    (* Arbitrator of IO *)
    let%hw_var blocked = Variable.wire ~default:gnd () in
    let%hw_var io_enable = Variable.wire ~default:gnd () in
    let%hw_var doing_io = Variable.reg reg_spec ~width:1 in
    let%hw_var cpu_enable = Variable.wire ~default:gnd () in
    let%hw_var doing_cpu = Variable.reg reg_spec ~width:1 in
    compile
      [ if_
          doing_io.value
          [ if_ i.mem_response.ready [ io_response_ready <-- vdd; doing_io <-- gnd ]
            @@ else_ [ io_enable <-- vdd; blocked <-- vdd ]
          ]
        @@ elif
             doing_cpu.value
             [ if_ i.mem_response.ready [ cpu_response_ready <-- vdd; doing_cpu <-- gnd ]
               @@ else_ [ cpu_enable <-- vdd; blocked <-- vdd ]
             ]
        @@ else_ []
      ; unless
          blocked.value
          [ if_ io.mem_request.enable [ io_enable <-- vdd; doing_io <-- vdd ]
            @@ elif cpu.request.enable [ cpu_enable <-- vdd; doing_cpu <-- vdd ]
            @@ else_ []
          ]
      ];
    let mem_request =
      Mem.Request.Of_signal.mux2
        io_enable.value
        { io.mem_request with enable = vdd }
        (Mem.Request.Of_signal.mux2
           cpu_enable.value
           { cpu.request with enable = vdd }
           (Mem.Request.Of_signal.zero ()))
    in
    { clear' = io.clear'
    ; mem_request
    ; to_host = io.to_host
    ; log_ready = io.log_ready
    ; error = io.error
    }
;;
