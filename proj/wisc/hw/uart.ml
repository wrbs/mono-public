open! Core
open! Hardcaml
open! Signal

open struct
  open Hardcaml_hobby_boards
  module Board = Board
  module Nexys = Nexys_a7_100t
  module Uart = Uart
  module Uart_types = Uart_types
end

module T = struct
  type 'a t =
    { data : 'a [@bits 8]
    ; valid : 'a
    ; ready : 'a
    }
  [@@deriving hardcaml]
end

include T

let clock_hz = Clockgen.clock_hz

let clocks_per_bit =
  Float.iround_nearest_exn
    (Float.of_int clock_hz /. Float.of_int Wisc.Uart_conventions.baud)
;;

let%expect_test _ =
  let effective_baud = Float.of_int clock_hz /. Float.of_int clocks_per_bit in
  let desired = Float.of_int Wisc.Uart_conventions.baud in
  let error = Percent.of_mult (Float.abs (effective_baud -. desired) /. desired) in
  print_s [%message (clocks_per_bit : int) (effective_baud : float) (error : Percent.t)];
  [%expect {| ((clocks_per_bit 25) (effective_baud 1996638.64) (error 16.8068bp)) |}]
;;

let create ?(fifo_capacity = 16) ?rts_when_used board ~clocking =
  let scope = Board.scope board |> Scope.sub_scope _ "uart" in
  let uart = Nexys.Uart.create board in
  let%hw.T.Of_signal board_uart = T.Of_signal.wires () in
  let config : _ Uart.Config.t =
    { data_bits = Uart_types.Data_bits.Enum.Of_signal.of_enum Eight
    ; parity = Uart_types.Parity.Enum.Of_signal.of_enum Even
    ; stop_bits = Uart_types.Stop_bits.Enum.Of_signal.of_enum One
    ; clocks_per_bit =
        of_unsigned_int ~width:Uart.Config.port_widths.clocks_per_bit clocks_per_bit
    }
  in
  let uart_rx =
    Uart.Rx.create
      ~align_rxdata_to_lsb:true
      scope
      { clocking; enable = vdd; config; rxd = uart.rxd }
  in
  let fifo =
    Fifo.create
      ~capacity:fifo_capacity
      ?nearly_full:rts_when_used
      ~clocking:{ Clocking.clock = clocking.clock; clear = clocking.clear }
      ~wr:uart_rx.data_out_valid
      ~d:(sel_bottom uart_rx.data_out ~width:8)
      ~rd:board_uart.ready
      ~underflow_check:true
      ~scope
      ~showahead:true
      ()
  in
  let uart_tx =
    Uart.Tx.create
      scope
      { clocking
      ; config
      ; data_in = gnd @: board_uart.data
      ; data_in_valid = board_uart.valid
      }
  in
  let%hw.T.Of_signal host_uart =
    { data = fifo.q; valid = ~:(fifo.empty); ready = uart_tx.data_in_ready }
  in
  let rts =
    match rts_when_used with
    | None -> gnd
    | Some (_ : int) -> fifo.nearly_full
  in
  Nexys.Uart.complete board { rts; txd = uart_tx.txd };
  let wire_board_uart x = T.Of_signal.assign board_uart x in
  ~host_uart, ~wire_board_uart
;;
