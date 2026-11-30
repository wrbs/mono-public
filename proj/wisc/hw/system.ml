open! Core
open! Hardcaml
open! Wisc
open! Signal

module I = struct
  type 'a t =
    { clocking : 'a Clocking.t
    ; from_host : 'a Uart.t
    ; ppu_clock : 'a
    ; from_ppu : 'a Mapper.From_ppu.t
    ; board_input : 'a Mapper.Board_input.t
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { clear' : 'a
    ; to_host : 'a Uart.t
    ; to_ppu : 'a Mapper.To_ppu.t
    ; error : 'a
    ; ps2_drive : 'a Ps2.Drive.t
    }
  [@@deriving hardcaml]
end

let create =
  let module H = Hierarchy.In_scope (I) (O) in
  fun scope ->
    H.hierarchical ~name:"system" ~scope
    @@ fun scope i ->
    let mem_response = Mem.Response.Of_signal.wires () in
    let log = With_valid.Of_signal.wires 16 in
    let controller =
      Controller.create
        scope
        { clocking = i.clocking; mem_response; from_host = i.from_host; log }
    in
    let clear' = controller.clear' in
    let clocking = { i.clocking with clear = clear' } in
    let mapper =
      Mapper.create
        scope
        { clocking
        ; request = controller.mem_request
        ; ppu_clock = i.ppu_clock
        ; from_ppu = i.from_ppu
        ; board_input = i.board_input
        ; log_ready = controller.log_ready
        }
    in
    Mem.Response.Of_signal.assign mem_response mapper.response;
    assign log.valid mapper.log.valid;
    assign log.value mapper.log.value;
    { clear'
    ; to_host = controller.to_host
    ; to_ppu = mapper.to_ppu
    ; error = controller.error
    ; ps2_drive = mapper.ps2_drive
    }
;;
