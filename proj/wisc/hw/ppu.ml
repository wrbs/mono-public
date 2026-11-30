open! Core
open! Hardcaml
open! Signal

open struct
  module Vram = Mapper.Vram
end

let t1920x1080_50hz : Hardcaml_hobby_boards.Vga.Spec.t =
  { clock_hz = 148_500_000
  ; horizontal_timing = { sync = 44; back_porch = 148; active = 1920; front_porch = 528 }
  ; vertical_timing = { sync = 5; back_porch = 36; active = 1080; front_porch = 4 }
  }
;;

(* helps with audio sync to be in pal-land 50hz *)
let spec =
  (* Hardcaml_hobby_boards.Vga.Spec.t1920x1080_60hz *)
  t1920x1080_50hz
;;

let screen_width = 1920
let tile_width = screen_width / 8
let vga_clock_hz = spec.clock_hz
let widths = Vram.Addr.port_widths

module Graphics_fetcher = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; tile : 'a [@bits 16] (* Should change only on step = 0 *)
      ; step : 'a [@bits 3]
      ; line_in_cell : 'a [@bits 13]
      ; font : 'a [@bits 16]
      ; bg_graphics : 'a [@bits 16]
      ; fg_graphics : 'a [@bits 16]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { font_addr : 'a [@bits widths.font]
      ; bg_graphics_addr : 'a [@bits widths.bg_graphics]
      ; fg_graphics_addr : 'a [@bits widths.fg_graphics]
      ; resulting_palette : 'a [@bits widths.palette]
      }
    [@@deriving hardcaml]
  end

  module Layer_state = struct
    type 'a t =
      { graphics : 'a array [@bits 8] [@length 3]
      ; palette : 'a array [@bits 16] [@length 4]
      }
    [@@deriving hardcaml]
  end

  let switch_n x cases =
    Always.switch
      x
      (List.map cases ~f:(Tuple2.map_fst ~f:(of_unsigned_int ~width:(width x))))
  ;;

  let layer_fetcher scope ~reg_spec ~step ~base ~fetched ~line_in_cell =
    let open Always in
    let pending = Layer_state.Of_always.cut_through_reg reg_spec in
    let cur = Layer_state.Of_always.reg reg_spec in
    let%hw_var fetch_offset = Variable.wire ~default:(zero 4) () in
    let fetched_part =
      mux2 (lsb line_in_cell) (sel_bottom fetched ~width:8) (sel_top fetched ~width:8)
    in
    let shift var = var <-- sll var.value ~by:1 in
    let graphics_offset = msbs line_in_cell |> uresize ~width:4 in
    compile
      [ switch_n
          step
          [ 0, [ fetch_offset <-- graphics_offset ]
          ; ( 1
            , [ pending.graphics.(0) <-- fetched_part
              ; fetch_offset <-- graphics_offset +:. 4
              ] )
          ; ( 2
            , [ pending.graphics.(1) <-- fetched_part
              ; fetch_offset <-- graphics_offset +:. 8
              ] )
          ; 3, [ pending.graphics.(2) <-- fetched_part; fetch_offset <--. 12 ]
          ; 4, [ pending.palette.(0) <-- fetched; fetch_offset <--. 13 ]
          ; 5, [ pending.palette.(1) <-- fetched; fetch_offset <--. 14 ]
          ; 6, [ pending.palette.(2) <-- fetched; fetch_offset <--. 15 ]
          ; ( 7
            , [ pending.palette.(3) <-- fetched
              ; Layer_state.Of_always.assign cur (Layer_state.Of_always.value pending)
              ] )
          ]
      ; when_
          (step <>:. 7)
          [ shift cur.graphics.(0); shift cur.graphics.(1); shift cur.graphics.(2) ]
      ];
    let%hw addr = base @: fetch_offset.value in
    let%hw palette_index =
      cur.graphics
      |> Array.to_list
      |> List.map ~f:(fun reg -> msb reg.value)
      |> concat_msb
    in
    let palette =
      cur.palette
      |> Array.to_list
      |> List.concat_map ~f:(fun var ->
        let a, b = split_in_half_msb var.value in
        [ a; b ])
      |> mux palette_index
    in
    ( ~addr
    , ~palette
    , ~for_fg:( ~transparent:(no_bits_set palette_index)
              , ~bank:(sel_top cur.palette.(0).value ~width:8) ) )
  ;;

  let pick_half x ~line_in_cell =
    let hi, lo = split_in_half_msb x in
    mux2 (lsb line_in_cell) lo hi
  ;;

  let create scope (i : _ I.t) : _ O.t =
    let step = i.step in
    let scope = Scope.sub_scope scope "graphics_fetcher" in
    let reg_spec = Reg_spec.create ~clock:i.clock () in
    let line_in_cell = i.line_in_cell in
    (* Fetch params *)
    let%hw font_index = i.tile.:[6, 0] in
    let%hw bg_index = i.tile.:[6, 0] in
    let%hw fg_index = i.tile.:[15, 8] in
    (* Special: reads value of previous 8 cycles, that are then rendered *)
    let from_prev x = reg reg_spec x ~enable:(step ==:. 7) in
    let%hw render_graphical = from_prev i.tile.:(7) in
    let%hw font_bg = from_prev i.tile.:[11, 8] in
    let%hw font_fg = from_prev i.tile.:[15, 12] in
    (* Fetch cycles *)
    let%hw bg_graphics_addr, graphical_bg =
      let ~addr, ~palette, ~for_fg:_ =
        layer_fetcher
          (Scope.sub_scope scope "bg_fetch")
          ~reg_spec
          ~step
          ~base:bg_index
          ~line_in_cell
          ~fetched:i.bg_graphics
      in
      addr, uextend palette ~width:widths.palette
    in
    let%hw fg_graphics_addr, graphical_fg, fg_transparent =
      let ~addr, ~palette, ~for_fg:(~transparent, ~bank) =
        layer_fetcher
          (Scope.sub_scope scope "bg_fetch")
          ~reg_spec
          ~step
          ~base:fg_index
          ~line_in_cell:i.line_in_cell
          ~fetched:i.fg_graphics
      in
      let palette' = bank @: palette |> sel_bottom ~width:widths.palette in
      addr, palette', transparent
    in
    let font_addr = font_index @: msbs line_in_cell in
    let%hw font_render_fg =
      reg_fb reg_spec ~width:8 ~f:(fun cur ->
        mux2 (step ==:. 7) (pick_half i.font ~line_in_cell) (sll cur ~by:1))
    in
    let resulting_palette =
      mux2
        render_graphical
        (mux2 fg_transparent graphical_bg graphical_fg)
        (mux2 (msb font_render_fg) font_fg font_bg |> uextend ~width:widths.palette)
    in
    let o : _ O.t =
      { resulting_palette; bg_graphics_addr; fg_graphics_addr; font_addr }
    in
    o
  ;;

  let latency = 8
end

module I = struct
  type 'a t =
    { clock : 'a
    ; from_mapper : 'a Mapper.To_ppu.t
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { vga : 'a Hardcaml_hobby_boards.Nexys_a7_100t.Vga.O.t
    ; to_mapper : 'a Mapper.From_ppu.t
    }
  [@@deriving hardcaml]
end

let create =
  let module H = Hierarchy.In_scope (I) (O) in
  fun scope ->
    H.hierarchical ~scope ~name:"ppu"
    @@ fun scope i ->
    let reg_spec = Reg_spec.create ~clock:i.clock () in
    let hscan =
      Hardcaml_hobby_boards.Vga.Scan.create
        (Scope.sub_scope scope "hscan")
        reg_spec
        ~enable:vdd
        spec.horizontal_timing
    in
    let vscan =
      Hardcaml_hobby_boards.Vga.Scan.create
        (Scope.sub_scope scope "vscan")
        reg_spec
        ~enable:(hscan.last &: hscan.is_front_porch)
        spec.vertical_timing
    in
    let line_in_cell = sel_bottom vscan.counter ~width:3 in
    let tile_addr, in_right =
      let open Always in
      let col, within_col = hscan.counter |> split_in_half_lsb ~lsbs:3 in
      let%hw_var tile_addr = Variable.reg reg_spec ~width:14 in
      let%hw_var in_right = Variable.reg reg_spec ~width:1 in
      let () =
        compile
          [ when_ (vscan.is_front_porch &: vscan.last) [ tile_addr <--. 0 ]
          ; when_ (hscan.is_front_porch &: hscan.last) [ in_right <--. 0 ]
          ; when_
              (vscan.is_active
               &: hscan.is_active
               &: (within_col
                   ==:. 4
                        (* safe time to incr as it just needs to be good at end/start of
                           cycle *)))
              [ if_
                  (col ==:. (tile_width / 2) - 1)
                  [ in_right <-- vdd; decr tile_addr ~by:((tile_width / 2) - 1) ]
                @@ elif
                     (col ==:. tile_width - 1 &: (line_in_cell <>:. 7))
                     (* the next line shows the same tile row again *)
                     [ decr tile_addr ~by:((tile_width / 2) - 1) ]
                @@ else_ [ incr tile_addr ]
              ]
          ]
      in
      tile_addr.value, in_right.value
    in
    (* I wrote the state machine expecting the tile to change on step = 0, so we need the
       first 'fetch tyle' step to be 7 *)
    let fetch_step = (hscan.counter |> sel_bottom ~width:3) -:. 1 in
    let tile =
      reg
        reg_spec
        ~enable:(fetch_step ==:. 7)
        (mux2 in_right i.from_mapper.data.right_tile i.from_mapper.data.left_tile)
    in
    let graphics_fetcher =
      Graphics_fetcher.create
        scope
        { clock = i.clock
        ; tile
        ; step = fetch_step
        ; line_in_cell
        ; font = i.from_mapper.data.font
        ; bg_graphics = i.from_mapper.data.bg_graphics
        ; fg_graphics = i.from_mapper.data.fg_graphics
        }
    in
    let frame_parity =
      (* switches after the last active pixel of the frame, i.e. at the start of vblank.
         ([vscan.last] is only ever high in the horizontal front porch.) *)
      reg_fb
        reg_spec
        ~width:1
        ~f:(fun x -> ~:x)
        ~enable:
          (vscan.is_active
           &: (vscan.counter ==:. spec.vertical_timing.active - 1)
           &: hscan.is_active
           &: hscan.last)
    in
    let latency =
      1 (* we slow fetcher by 1 *)
      + Graphics_fetcher.latency (* before rendering tile *)
      + 1 (* palette fetch *)
      + 1 (* output register for each component *)
    in
    (* VGA needs black outside the active region (monitors take the black level from the
       porches) *)
    let visible =
      pipeline reg_spec (vscan.is_active &: hscan.is_active) ~n:(latency - 1)
    in
    let or_blank x = mux2 (i.from_mapper.render_enable &: visible) x (zero 4) in
    let red = or_blank i.from_mapper.data.palette.:[11, 8] in
    let green = or_blank i.from_mapper.data.palette.:[7, 4] in
    let blue = or_blank i.from_mapper.data.palette.:[3, 0] in
    { to_mapper =
        { addr =
            { left_tile = tile_addr
            ; right_tile = tile_addr
            ; font = graphics_fetcher.font_addr
            ; bg_graphics = graphics_fetcher.bg_graphics_addr
            ; fg_graphics = graphics_fetcher.fg_graphics_addr
            ; palette = graphics_fetcher.resulting_palette
            }
        ; frame_parity = pipeline reg_spec frame_parity ~n:latency
        }
    ; vga =
        { red = reg reg_spec red
        ; green = reg reg_spec green
        ; blue = reg reg_spec blue
        ; horizontal_sync = pipeline reg_spec ~:(hscan.is_sync) ~n:latency
        ; vertical_sync = pipeline reg_spec ~:(vscan.is_sync) ~n:latency
        }
    }
;;
