open! Core
open! Hardcaml
open! Signal
open! Wisc

let escape_char = of_char Uart_conventions.escape_char
let escaped_escape = of_char Uart_conventions.escaped_escape
let reset_char = of_char Uart_conventions.reset_char
let log_char = of_char Uart_conventions.log_char

module I = struct
  type 'a t =
    { clocking : 'a Clocking.t
    ; from_host_raw : 'a Uart.t
    ; to_host : 'a Uart.t
    ; escape_output : 'a
    ; multi_byte_message : 'a
    ; log : 'a With_valid.t [@bits 16]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { clear' : 'a
    ; from_host : 'a Uart.t
    ; to_host_raw : 'a Uart.t
    ; log_ready : 'a
    }
  [@@deriving hardcaml]
end

let input_unescaper scope ~reg_spec ~(from_host_raw : 'a Uart.t) ~downstream_ready =
  let open Always in
  let%hw_var escaping = Variable.reg ~width:1 reg_spec in
  let%hw_var reset_requested = Variable.wire ~default:gnd () in
  let%hw_var ready = Variable.wire ~default:gnd () in
  let%hw_var input_valid = Variable.wire ~default:gnd () in
  let%hw_var data = Variable.wire ~default:(zero 8) () in
  compile
    [ when_
        from_host_raw.valid
        [ if_
            escaping.value
            [ ready <-- vdd
            ; escaping <-- gnd
            ; switch
                from_host_raw.data
                [ escape_char, [ escaping <-- vdd ]
                ; ( escaped_escape
                  , [ data <-- escape_char
                    ; input_valid <-- vdd
                    ; ready <-- downstream_ready
                    ; when_ ~:downstream_ready [ escaping <-- vdd ]
                    ] )
                ; reset_char, [ reset_requested <-- vdd ]
                ]
            ]
          @@ else_
               [ if_
                   (from_host_raw.data ==: escape_char)
                   [ escaping <-- vdd; ready <-- vdd ]
                 @@ else_
                      [ data <-- from_host_raw.data
                      ; input_valid <-- vdd
                      ; ready <-- downstream_ready
                      ]
               ]
        ]
    ];
  let unescaped : _ With_valid.t = { value = data.value; valid = input_valid.value } in
  unescaped, ~ready_for_input:ready.value, ~reset_requested:reset_requested.value
;;

module Log_state = struct
  type t =
    | Idle
    | Marker
    | Hi
    | Lo
  [@@deriving enumerate, compare ~localize, sexp_of]
end

module Output_state = struct
  type t =
    | Normal
    | Escaped
    | Reset_escape
    | Reset_command
  [@@deriving enumerate, compare ~localize, sexp_of]
end

let create =
  let module H = Hierarchy.In_scope (I) (O) in
  fun scope ->
    H.hierarchical ~name:"uart_escape_handler" ~scope
    @@ fun scope i ->
    let open Always in
    let reg_spec = Clocking.to_spec i.clocking in
    let unescaped_input, ~reset_requested, ~ready_for_input =
      input_unescaper
        (Scope.sub_scope scope "input_unescaper")
        ~reg_spec
        ~from_host_raw:i.from_host_raw
        ~downstream_ready:i.to_host.ready
    in
    let%hw.State_machine output_state =
      State_machine.create (module Output_state) reg_spec
    in
    let%hw_var ready_for_output = Variable.wire ~default:gnd () in
    (* Log: the word, high byte first, between any two bytes of [to_host] (so never
       waiting on it), though pending [to_host] goes first. From sending a byte with
       [multi_byte_message] high until it goes low, the host may be mid message, so logs
       are marked with an escaped [log_char]. *)
    let%hw.State_machine log_state = State_machine.create (module Log_state) reg_spec in
    let%hw_var log_word = Variable.reg ~width:16 reg_spec in
    let%hw log_selected =
      log_state.is Hi |: log_state.is Lo |: (log_state.is Marker &: ~:(i.to_host.valid))
    in
    let%hw escape_logs =
      reg_fb reg_spec ~width:1 ~f:(fun escape_logs ->
        i.multi_byte_message
        &: (escape_logs |: (i.to_host.valid &: ready_for_output.value)))
    in
    let to_host_valid = log_selected |: i.to_host.valid in
    let to_host_data =
      mux2
        log_selected
        (mux2
           (log_state.is Marker &: escape_logs)
           log_char
           (mux2
              (log_state.is Lo)
              (sel_bottom log_word.value ~width:8)
              (sel_top log_word.value ~width:8)))
        i.to_host.data
    in
    let escape_output =
      mux2 log_selected (log_state.is Marker &: escape_logs) i.escape_output
    in
    let%hw_var escaped_char = Variable.reg ~width:8 reg_spec in
    let%hw_var output_data = Variable.wire ~default:(zero 8) () in
    let%hw_var output_valid = Variable.wire ~default:gnd () in
    let output data = proc [ output_valid <-- vdd; output_data <-- data ] in
    let output_escaped data =
      proc [ output escape_char; escaped_char <-- data; output_state.set_next Escaped ]
    in
    compile
      [ when_
          (log_state.is Idle &: i.log.valid)
          [ log_word <-- i.log.value; log_state.set_next Marker ]
      ; if_
          reset_requested
          [ if_
              i.from_host_raw.ready
              [ output escape_char; output_state.set_next Reset_command ]
            @@ else_ [ output_state.set_next Reset_escape ]
          ]
        @@ else_
             [ when_
                 i.from_host_raw.ready
                 [ output_state.switch
                     [ ( Normal
                       , [ ready_for_output <-- ~:log_selected
                         ; when_
                             to_host_valid
                             [ if_ escape_output [ output_escaped to_host_data ]
                               @@ elif
                                    (to_host_data ==: escape_char)
                                    [ output_escaped escaped_escape ]
                               @@ else_ [ output to_host_data ]
                             ; when_
                                 log_selected
                                 [ log_state.switch
                                     [ ( Marker
                                       , [ if_ escape_logs [ log_state.set_next Hi ]
                                           @@ else_ [ log_state.set_next Lo ]
                                         ] )
                                     ; Hi, [ log_state.set_next Lo ]
                                     ; Lo, [ log_state.set_next Idle ]
                                     ; Idle, []
                                     ]
                                 ]
                             ]
                         ] )
                     ; ( Escaped
                       , [ output escaped_char.value; output_state.set_next Normal ] )
                     ; ( Reset_escape
                       , [ output escape_char; output_state.set_next Reset_command ] )
                     ; Reset_command, [ output reset_char; output_state.set_next Normal ]
                     ]
                 ]
             ]
      ];
    let clear' =
      i.clocking.clear
      |: reset_requested
      |: output_state.is Reset_escape
      |: output_state.is Reset_command
    in
    { clear'
    ; from_host =
        { data = unescaped_input.value
        ; valid = unescaped_input.valid
        ; ready = ready_for_output.value
        }
    ; to_host_raw =
        { data = output_data.value; valid = output_valid.value; ready = ready_for_input }
    ; log_ready = log_state.is Idle
    }
;;
