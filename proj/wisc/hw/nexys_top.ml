open! Core
open! Hardcaml
open! Signal

open struct
  open Hardcaml_hobby_boards
  module Board = Board
  module Nexys = Nexys_a7_100t
end

let get_clocking board =
  let nexys_clock = Nexys.Clock_and_reset.create board in
  let%tydi { clock; vga_clock; locked } =
    Clockgen.hierarchical
      (Board.scope board)
      { clock_100 = nexys_clock.clock_100; reset = ~:(nexys_clock.reset_n) }
  in
  (* [locked] is asynchronous to [clock]: synchronise it before using it as a clear *)
  let clear = pipeline (Reg_spec.create ~clock ()) ~n:2 ~:locked in
  ({ clock; clear } : _ Clocking.t), ~vga_clock
;;

let board_input board ~(clocking : _ Clocking.t) : _ Mapper.Board_input.t =
  let spec = Clocking.to_spec clocking in
  (* sampling every 5ms debounces, as switches settle faster than that *)
  let sample =
    let max = (Clockgen.clock_hz / 200) - 1 in
    reg_fb spec ~width:(num_bits_to_represent max) ~f:(mod_counter ~max) ==:. 0
  in
  let debounce x =
    Clocking.Cdc.reg_no_clear_with_async_reg_annotation
      ~num_additional_pipeline_stages:1
      clocking
      x
    |> reg spec ~enable:sample
  in
  let%tydi { up; down; left; right; center } = Nexys.Buttons.create board in
  { buttons =
      Mapper.Board_input.Buttons.map
        { u = up; d = down; l = left; r = right; c = center }
        ~f:debounce
  ; switches = debounce (Nexys.Switches.create board)
  ; ps2 =
      (let%tydi { clock; data } = Nexys.Ps2.create board in
       { clock; data })
  }
;;

let create () =
  let board = Board.create () in
  let clocking, ~vga_clock = get_clocking board in
  let ~host_uart, ~wire_board_uart = Uart.create board ~clocking in
  let from_ppu = Mapper.From_ppu.Of_signal.wires () in
  let system =
    System.create
      (Board.scope board)
      { clocking
      ; from_host = host_uart
      ; from_ppu
      ; ppu_clock = vga_clock
      ; board_input = board_input board ~clocking
      }
  in
  let ppu =
    Ppu.create (Board.scope board) { clock = vga_clock; from_mapper = system.to_ppu }
  in
  Mapper.From_ppu.Of_signal.assign from_ppu ppu.to_mapper;
  Nexys.Vga.complete board ppu.vga;
  (* open-drain: drive low or release (the pins have pull-ups) *)
  let open_drain low : _ With_valid.t = { valid = low; value = gnd } in
  Nexys.Ps2.complete
    board
    { clock = open_drain system.ps2_drive.clock_low
    ; data = open_drain system.ps2_drive.data_low
    };
  wire_board_uart system.to_host;
  board
;;
