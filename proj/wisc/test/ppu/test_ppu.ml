open! Core
open! Hardcaml
open! Signal
module Mapper = Wisc_hw.Mapper
module Ppu = Wisc_hw.Ppu
module Vram = Mapper.Vram

(* Drives [Ppu] from BRAMs built exactly like [Mapper.Vram] (same primitive, default read
   latency of 1 on port B), loads distinctive pseudo-random VRAM content through port A,
   simulates two frames and checks the VGA output against the README "Tile formats"
   semantics (as modelled by [Emu.Machine.pixel]). *)

let h = Ppu.spec.horizontal_timing
let v = Ppu.spec.vertical_timing
let h_total = h.sync + h.back_porch + h.active + h.front_porch
let v_total = v.sync + v.back_porch + v.active + v.front_porch
let frame_cycles = h_total * v_total
let half = 1920 / 8 / 2

let sizes : int Vram.t =
  let tile = 1920 / 8 * (1080 / 8) / 2 in
  { left_tile = tile
  ; right_tile = tile
  ; font = 128 * 4
  ; bg_graphics = 128 * 16
  ; fg_graphics = 256 * 16
  ; palette = 4 * 256
  }
;;

let ram_index : int Vram.t =
  { left_tile = 0
  ; right_tile = 1
  ; font = 2
  ; fg_graphics = 3
  ; bg_graphics = 4
  ; palette = 5
  }
;;

module I = struct
  type 'a t =
    { clock : 'a
    ; render_enable : 'a
    ; write_enable : 'a
    ; write_ram : 'a [@bits 3]
    ; write_addr : 'a [@bits 14]
    ; write_data : 'a [@bits 16]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { vga : 'a Hardcaml_hobby_boards.Nexys_a7_100t.Vga.O.t
    ; frame_parity : 'a
    }
  [@@deriving hardcaml]
end

let create scope (i : _ I.t) : _ O.t =
  let from_ppu = Mapper.From_ppu.Of_signal.wires () in
  let ram index size addr_b =
    let write_enable = i.write_enable &: (i.write_ram ==:. index) in
    let _, q =
      Hardcaml_xilinx.True_dual_port_ram.create
        ~build_mode:Simulation
        ()
        ~clock_a:i.clock
        ~clock_b:i.clock
        ~clear_a:gnd
        ~clear_b:gnd
        ~size
        ~port_a:
          { address = sel_bottom i.write_addr ~width:(address_bits_for size)
          ; data = i.write_data
          ; read_enable = ~:write_enable
          ; write_enable
          }
        ~port_b:
          { address = addr_b; data = zero 16; read_enable = vdd; write_enable = gnd }
    in
    q
  in
  let data = Vram.Data.map3 ram_index sizes from_ppu.addr ~f:ram in
  let ppu =
    Ppu.create
      scope
      { clock = i.clock; from_mapper = { render_enable = i.render_enable; data } }
  in
  Mapper.From_ppu.Of_signal.assign from_ppu ppu.to_mapper;
  { vga = ppu.vga; frame_parity = ppu.to_mapper.frame_parity }
;;

module Sim = Cyclesim.With_interface (I) (O)

(* Pseudo-random content, so that any shift in x/y, swapped halves, wrong byte/plane/bank
   selection etc. shows up as mismatches. Palette entry i = i, so the RGB output is the
   palette index itself. *)
let content () : int array Vram.t =
  let rs = Random.State.make [| 2026 |] in
  let mem =
    Vram.Data.map sizes ~f:(fun n ->
      Array.init n ~f:(fun _ -> Random.State.int rs 0x10000))
  in
  { mem with palette = Array.init sizes.palette ~f:Fn.id }
;;

let tile_at (mem : int array Vram.t) ~col ~row =
  if col < half
  then mem.left_tile.((row * half) + col)
  else mem.right_tile.((row * half) + col - half)
;;

module Kind = struct
  type t =
    | Font_off
    | Font_on
    | Bg (* graphics cell, fg transparent *)
    | Fg_bank of int
  [@@deriving sexp_of, compare ~localize]
end

(* README "Tile formats"; a transcription of [Emu.Machine.pixel], returning the palette
   index (and which case of the format it came from). *)
let palette_index (mem : int array Vram.t) ~tile ~x ~y : int * Kind.t =
  let line = y land 7
  and px = x land 7 in
  let row_byte word = if line land 1 = 0 then word lsr 8 else word land 0xFF in
  let bit byte = (byte lsr (7 - px)) land 1 in
  if tile land 0x80 = 0
  then (
    let glyph = tile land 0x7F in
    let on = bit (row_byte mem.font.((glyph * 4) + (line / 2))) in
    if on = 1 then (tile lsr 12) land 0xF, Font_on else (tile lsr 8) land 0xF, Font_off)
  else (
    let layer gfx idx =
      let w k = gfx.((idx * 16) + k) in
      let p plane = bit (row_byte (w ((plane * 4) + (line / 2)))) in
      let pi = (p 0 lsl 2) lor (p 1 lsl 1) lor p 2 in
      let entry =
        let pw = w (12 + (pi / 2)) in
        if pi land 1 = 0 then pw lsr 8 else pw land 0xFF
      in
      pi, entry, w 12 lsr 8
    in
    let _, bg_entry, _ = layer mem.bg_graphics (tile land 0x7F) in
    let fg_pi, fg_entry, fg_bank = layer mem.fg_graphics (tile lsr 8) in
    if fg_pi = 0
    then bg_entry, Bg
    else (fg_bank lsl 8) lor fg_entry land 0x3FF, Fg_bank (fg_bank land 3))
;;

let index_and_kind mem ~x ~y =
  palette_index mem ~tile:(tile_at mem ~col:(x / 8) ~row:(y / 8)) ~x ~y
;;

let expected mem ~x ~y = mem.Vram.palette.(fst (index_and_kind mem ~x ~y))

module Sample = struct
  (* rgb in bits 11:0 *)
  let rgb s = s land 0xFFF
  let hsync s = (s lsr 12) land 1
  let vsync s = (s lsr 13) land 1
  let parity s = (s lsr 14) land 1
end

type result =
  { mem : int array Vram.t
  ; samples : int array (* indexed by cycle, value after that cycle's clock edge *)
  }

let run () =
  let mem = content () in
  let sim = Sim.create (create (Scope.create ~flatten_design:true ())) in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs sim in
  let n = (2 * frame_cycles) + 4000 in
  let samples = Array.create ~len:n 0 in
  let cycle = ref 0 in
  let step () =
    Cyclesim.cycle sim;
    let b r = Bits.to_int_trunc !r in
    samples.(!cycle)
    <- (b o.vga.red lsl 8)
       lor (b o.vga.green lsl 4)
       lor b o.vga.blue
       lor (b o.vga.horizontal_sync lsl 12)
       lor (b o.vga.vertical_sync lsl 13)
       lor (b o.frame_parity lsl 14);
    cycle := !cycle + 1
  in
  i.render_enable := Bits.vdd;
  (* Load during frame 0's vertical blanking; frame 1 is the one checked. *)
  i.write_enable := Bits.vdd;
  Vram.Data.iter2 ram_index mem ~f:(fun index data ->
    i.write_ram := Bits.of_unsigned_int ~width:3 index;
    Array.iteri data ~f:(fun addr d ->
      i.write_addr := Bits.of_unsigned_int ~width:14 addr;
      i.write_data := Bits.of_unsigned_int ~width:16 d;
      step ()));
  i.write_enable := Bits.gnd;
  while !cycle < n do
    step ()
  done;
  { mem; samples }
;;

let result = lazy (run ())

let falling_edges samples ~f =
  let edges = ref [] in
  for t = Array.length samples - 1 downto 1 do
    if f samples.(t - 1) = 1 && f samples.(t) = 0 then edges := t :: !edges
  done;
  !edges
;;

(* [None] if the pulse is still low at the end of the recording *)
let low_width samples ~f t =
  let rec go u =
    if u >= Array.length samples
    then None
    else if f samples.(u) = 0
    then go (u + 1)
    else Some (u - t)
  in
  go t
;;

let counts l =
  List.sort_and_group l ~compare:Int.compare
  |> List.map ~f:(fun g -> List.hd_exn g, List.length g)
;;

(* The vsync leading edge of frame 1 (frame 0 is used to load VRAM) *)
let frame_start { samples; _ } = List.hd_exn (falling_edges samples ~f:Sample.vsync)
let active_start_in_line = h.sync + h.back_porch
let active_start_line = v.sync + v.back_porch

(* Position of a cycle relative to the frame start (the vsync leading edge) *)
let position ~frame t =
  let d = (t - frame) % frame_cycles in
  let line = d / h_total
  and hpos = d mod h_total in
  let y = line - active_start_line
  and x = hpos - active_start_in_line in
  [%message (line : int) (hpos : int) (x : int) (y : int)]
;;

(* The cycle at which pixel (x, y) of the frame starting at [frame] must be output *)
let pixel_cycle ~frame ~x ~y =
  frame + ((active_start_line + y) * h_total) + active_start_in_line + x
;;

let%expect_test "sync timing" =
  let { samples; _ } = force result in
  let hs = falling_edges samples ~f:Sample.hsync in
  let vs = falling_edges samples ~f:Sample.vsync in
  let periods l =
    List.zip_exn (List.drop_last_exn l) (List.tl_exn l)
    |> List.map ~f:(fun (a, b) -> b - a)
  in
  let widths ~f l = List.filter_map l ~f:(low_width samples ~f) in
  print_s
    [%message
      ""
        ~hsync_period:(counts (periods hs) : (int * int) list)
        ~hsync_low_width:(counts (widths ~f:Sample.hsync hs) : (int * int) list)
        ~vsync_period:(periods vs : int list)
        ~vsync_low_width:(widths ~f:Sample.vsync vs : int list)
        ~vsync_edge_minus_nearest_hsync_edge:
          (List.map vs ~f:(fun t ->
             t - Option.value_exn (List.find hs ~f:(fun e -> e >= t - (h_total / 2))))
           : int list)];
  (* Widths/periods match the spec (and CEA-861 1080p60, VIC 16): 44 of 2200 clocks, 5 of
     1125 lines, and vsync starts together with an hsync. Polarity: both are emitted
     active-low, but CEA-861 specifies positive (active-high) syncs for 1080p. *)
  [%expect
    {|
    ((hsync_period ((2640 2250))) (hsync_low_width ((44 2251)))
     (vsync_period (2970000)) (vsync_low_width (13200))
     (vsync_edge_minus_nearest_hsync_edge (0 0)))
    |}]
;;

let%expect_test "pixels" =
  let ({ mem; samples } as r) = force result in
  let frame = frame_start r in
  let mismatches ~dx ~dy =
    let bad = ref [] in
    for y = 0 to v.active - 1 do
      for x = 0 to h.active - 1 do
        let got = Sample.rgb samples.(pixel_cycle ~frame ~x:(x + dx) ~y:(y + dy)) in
        let want = expected mem ~x ~y in
        if got <> want then bad := (x, y, got, want) :: !bad
      done
    done;
    List.rev !bad
  in
  let bad = mismatches ~dx:0 ~dy:0 in
  let kinds =
    let tbl = Hashtbl.Poly.create () in
    for y = 0 to v.active - 1 do
      for x = 0 to h.active - 1 do
        Hashtbl.incr tbl (snd (index_and_kind mem ~x ~y))
      done
    done;
    Hashtbl.to_alist tbl |> List.sort ~compare:(fun (a, _) (b, _) -> Kind.compare a b)
  in
  print_s
    [%message
      ""
        ~mismatching_pixels:(List.length bad : int)
        ~first:(List.take bad 10 : (int * int * int * int) list)
        ~coverage:(kinds : (Kind.t * int) list)
        ~mismatches_if_one_pixel_late:(List.length (mismatches ~dx:1 ~dy:0) : int)
        ~mismatches_if_one_line_late:(List.length (mismatches ~dx:0 ~dy:1) : int)];
  [%expect
    {|
    ((mismatching_pixels 0) (first ())
     (coverage
      ((Font_off 521751) (Font_on 513833) (Bg 130040) ((Fg_bank 0) 255392)
       ((Fg_bank 1) 223545) ((Fg_bank 2) 216244) ((Fg_bank 3) 212795)))
     (mismatches_if_one_pixel_late 1483281)
     (mismatches_if_one_line_late 1483092))
    |}]
;;

let%expect_test "blanking is black" =
  let ({ samples; _ } as r) = force result in
  let frame = frame_start r in
  let lit = ref [] in
  for t = frame + frame_cycles - 1 downto frame do
    let d = t - frame in
    let line = d / h_total
    and hpos = d mod h_total in
    let active =
      line >= active_start_line
      && line < active_start_line + v.active
      && hpos >= active_start_in_line
      && hpos < active_start_in_line + h.active
    in
    if (not active) && Sample.rgb samples.(t) <> 0 then lit := t :: !lit
  done;
  print_s
    [%message
      ""
        ~non_black_blanking_cycles:(List.length !lit : int)
        ~first:(List.map (List.take !lit 3) ~f:(position ~frame) : Sexp.t list)];
  [%expect {| ((non_black_blanking_cycles 0) (first ())) |}]
;;

let%expect_test "frame parity" =
  let ({ samples; _ } as r) = force result in
  let frame = frame_start r in
  let toggles = ref [] in
  for t = Array.length samples - 1 downto 1 do
    if Sample.parity samples.(t - 1) <> Sample.parity samples.(t)
    then toggles := t :: !toggles
  done;
  (* [x = 1920] on the last line: the first cycle after the last active pixel *)
  print_s
    [%message
      ""
        ~toggle_period:
          (List.map
             (List.zip_exn (List.drop_last_exn !toggles) (List.tl_exn !toggles))
             ~f:(fun (a, b) -> b - a)
           : int list)
        ~toggles:(List.map !toggles ~f:(fun t -> position ~frame t) : Sexp.t list)];
  [%expect
    {|
    ((toggle_period (2970000))
     (toggles
      (((line 1120) (hpos 2112) (x 1920) (y 1079))
       ((line 1120) (hpos 2112) (x 1920) (y 1079)))))
    |}]
;;
