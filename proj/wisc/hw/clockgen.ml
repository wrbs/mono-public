open! Core
open! Hardcaml
open! Signal

(* VCO = 100MHz * [clkfbout_mult_f] / [divclk_divide] = 742.5MHz (must be 600-1200MHz on
   a -1 Artix-7, with a PFD of 100MHz / [divclk_divide] = 20MHz in 10-450MHz).

   - CLKOUT0: / [clkout0_divide_f] = ~49.916MHz system clock (25 clocks per UART bit is
     0.17% off 2Mbaud).
   - CLKOUT1: / [clkout1_divide] = 148.5MHz exactly, for [Ppu.vga_clock_hz].

   Found by brute force over the MMCME2 parameter space (fractional steps of 0.125 on
   CLKFBOUT_MULT_F and CLKOUT0_DIVIDE_F only): exact VGA, then minimal UART error with the
   system clock <= 50MHz. *)
let divclk_divide = 5
let clkfbout_mult_f = 37.125
let clkout0_divide_f = 14.875
let clkout1_divide = 5
let vco_hz = 100_000_000. *. clkfbout_mult_f /. Float.of_int divclk_divide
let clock_hz = Float.iround_nearest_exn (vco_hz /. clkout0_divide_f)
let vga_clock_hz = Float.iround_nearest_exn (vco_hz /. Float.of_int clkout1_divide)

let%expect_test _ =
  print_s [%message (vco_hz : float) (clock_hz : int) (vga_clock_hz : int)];
  [%expect {| ((vco_hz 742500000) (clock_hz 49915966) (vga_clock_hz 148500000)) |}];
  [%test_result: int] vga_clock_hz ~expect:Ppu.vga_clock_hz
;;

let primitive name in_ =
  let inst = Instantiation.create ~name ~inputs:[ "I", in_ ] ~outputs:[ "O", 1 ] () in
  Instantiation.output inst "O"
;;

let ibuf = primitive "IBUF"
let bufg = primitive "BUFG"

let mmcme2_base ~clkin1 ~clkfbin ~reset =
  let inst =
    Instantiation.create
      ~name:"MMCME2_BASE"
      ~instance:"mmcm"
      ~parameters:
        [ Parameter.create ~name:"BANDWIDTH" ~value:(String "OPTIMIZED")
        ; Parameter.create ~name:"CLKIN1_PERIOD" ~value:(Real 10.)
        ; Parameter.create ~name:"DIVCLK_DIVIDE" ~value:(Int divclk_divide)
        ; Parameter.create ~name:"CLKFBOUT_MULT_F" ~value:(Real clkfbout_mult_f)
        ; Parameter.create ~name:"CLKOUT0_DIVIDE_F" ~value:(Real clkout0_divide_f)
        ; Parameter.create ~name:"CLKOUT1_DIVIDE" ~value:(Int clkout1_divide)
        ]
      ~inputs:[ "CLKIN1", clkin1; "CLKFBIN", clkfbin; "PWRDWN", gnd; "RST", reset ]
      ~outputs:
        [ "CLKOUT0", 1
        ; "CLKOUT0B", 1
        ; "CLKOUT1", 1
        ; "CLKOUT1B", 1
        ; "CLKOUT2", 1
        ; "CLKOUT2B", 1
        ; "CLKOUT3", 1
        ; "CLKOUT3B", 1
        ; "CLKOUT4", 1
        ; "CLKOUT5", 1
        ; "CLKOUT6", 1
        ; "CLKFBOUT", 1
        ; "CLKFBOUTB", 1
        ; "LOCKED", 1
        ]
      ()
  in
  (* Vivado names the generated clocks after the nets on these pins *)
  ( ~clkout0:(Instantiation.output inst "CLKOUT0" -- "clock_cpu")
  , ~clkout1:(Instantiation.output inst "CLKOUT1" -- "clock_vga")
  , ~clkfbout:(Instantiation.output inst "CLKFBOUT" -- "mmcm_feedback")
  , ~locked:(Instantiation.output inst "LOCKED") )
;;

module I = struct
  type 'a t =
    { clock_100 : 'a
    ; reset : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { clock : 'a
    ; vga_clock : 'a
    ; locked : 'a
    }
  [@@deriving hardcaml]
end

let create _scope (i : _ I.t) : _ O.t =
  let clkfb = wire 1 in
  let ~clkout0, ~clkout1, ~clkfbout, ~locked =
    mmcme2_base ~clkin1:(ibuf i.clock_100) ~clkfbin:clkfb ~reset:i.reset
  in
  assign clkfb (bufg clkfbout);
  { clock = bufg clkout0; vga_clock = bufg clkout1; locked }
;;

let hierarchical scope input =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~scope ~name:"clockgen" create input
;;
