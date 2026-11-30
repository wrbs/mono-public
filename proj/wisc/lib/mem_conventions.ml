open! Core
open! Ints

let mapper_reg = U16.of_int_exn 0x3FFF
let switches_reg = U16.of_int_exn 0x3FFE
let buttons_reg = U16.of_int_exn 0x3FFD
let keyboard_reg = U16.of_int_exn 0x3FFC
let keyboard_send_reg = U16.of_int_exn 0x3FFB
let log_reg = U16.of_int_exn 0x3FF8

module Banks = struct
  let vram = 0xC
  let screen_left = 0xD
  let screen_right = 0xE
  let set_both ~hi ~lo = U16.of_int_exn (((hi land 0xFF) lsl 8) lor (lo land 0xFF))
  let set_hi hi = set_both ~hi ~lo:0
  let set_lo lo = set_both ~hi:0 ~lo
  let set_default = set_both ~hi:2 ~lo:1
end

module Vram_offsets = struct
  (* Cur bits:
     {v
        ╭─╴left_tile╶╴14
        ├─╴right_tile╶╴14
        ├─╴font╶╴9
        ├─╴fg_graphics╶╴12
        ├─╴bg_graphics╶╴11
        ╰─╴palette╶╴10
     v}

     So we do for expansion 0 0 0 0 dcba9876543210 00[  bg      ] 010[ fg      ]
     10000[ font  ] 1100[ palette]
  *)

  let bg_graphics = 0x000
  let fg_graphics = 0x100
  let font = 0x200
  let palette = 0x300
end
