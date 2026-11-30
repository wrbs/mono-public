open! Core
open! Hardcaml
open! Signal
open! Wisc

module Vram = struct
  module T = struct
    type 'a t =
      { left_tile : 'a
      ; right_tile : 'a
      ; font : 'a
      ; fg_graphics : 'a
      ; bg_graphics : 'a
      ; palette : 'a
      }
    [@@deriving hardcaml ~pre]
  end

  type 'a t = 'a T.t =
    { left_tile : 'a
    ; right_tile : 'a
    ; font : 'a
    ; fg_graphics : 'a
    ; bg_graphics : 'a
    ; palette : 'a
    }
  [@@deriving sexp_of]

  module Enables = struct
    include T
    include functor Hardcaml.Interface.Make
  end

  let sizes =
    let tile = 1920 / 8 * (1080 / 8) / 2 in
    { left_tile = tile
    ; right_tile = tile
    ; font = 128 * 4
    ; bg_graphics = 128 * 16
    ; fg_graphics = 256 * 16
    ; palette = 4 * 256
    }
  ;;

  module Data = struct
    include T

    let port_names_and_widths = map port_names_and_widths ~f:(fun (name, _) -> name, 16)

    include functor Hardcaml.Interface.Make
  end

  module Addr = struct
    include T

    let port_names_and_widths =
      map2 port_names_and_widths sizes ~f:(fun (name, _) size ->
        name, address_bits_for size)
    ;;

    include functor Hardcaml.Interface.Make

    let%expect_test "sizes" =
      Expectree.sexp_to_string [%sexp (port_widths : int t)] |> print_endline;
      [%expect
        {|
        ╭─╴left_tile╶╴14
        ├─╴right_tile╶╴14
        ├─╴font╶╴9
        ├─╴fg_graphics╶╴12
        ├─╴bg_graphics╶╴11
        ╰─╴palette╶╴10
        |}]
    ;;
  end

  module I = struct
    type 'a t =
      { clock_a : 'a
      ; clock_b : 'a
      ; addr_a : 'a Addr.t
      ; write_a : 'a Enables.t
      ; data_in_a : 'a Data.t
      ; addr_b : 'a Addr.t
      ; render_a : 'a
      ; frame_parity_b : 'a
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { a : 'a Data.t
      ; b : 'a Data.t
      ; render_b : 'a
      ; frame_parity_a : 'a
      }
    [@@deriving hardcaml]
  end

  let single_bit_cdc src_in ~(build_mode : Build_mode.t) ~dst_clock =
    match build_mode with
    | Simulation ->
      Clocking.Cdc.reg_no_clear_with_async_reg_annotation
        ~num_additional_pipeline_stages:1
        { clock = dst_clock; clear = gnd }
        src_in
    | Synthesis ->
      let instantiation =
        Instantiation.create
          ()
          ~name:"xpm_cdc_single"
          ~parameters:
            [ Parameter.create ~name:"DEST_SYNC_FF" ~value:(Int 2)
            ; Parameter.create ~name:"SRC_INPUT_REG" ~value:(Int 0)
            ; Parameter.create ~name:"INIT_SYNC_FF" ~value:(Int 0)
            ; Parameter.create ~name:"SIM_ASSERT_CHK" ~value:(Int 0)
            ]
          ~inputs:[ "src_clk", gnd; "src_in", src_in; "dest_clk", dst_clock ]
          ~outputs:[ "dest_out", 1 ]
      in
      Instantiation.output instantiation "dest_out"
  ;;

  let create ~build_mode =
    let f scope (i : _ I.t) : _ O.t =
      let rams =
        Addr.map5
          (Addr.zip Addr.port_names sizes)
          i.addr_a
          i.write_a
          i.data_in_a
          i.addr_b
          ~f:(fun (name, size) addr_a write_a data_in_a addr_b ->
            Hardcaml_xilinx.True_dual_port_ram.create
              ~scope
              ~build_mode
              ~simulation_name:name
              ~clock_a:i.clock_a
              ~clock_b:i.clock_b
              ~clear_a:gnd (* we don't clear rams, the clear is for 'enabled' *)
              ~clear_b:gnd
              ~port_a:
                { address = addr_a
                ; data = data_in_a
                ; read_enable = ~:write_a
                ; write_enable = write_a
                }
              ~port_b:
                { address = addr_b
                ; data = zero 16
                ; read_enable = vdd
                ; write_enable = gnd
                }
              ~size
              ())
      in
      let a = Data.map rams ~f:Tuple2.get1 in
      let b = Data.map rams ~f:Tuple2.get2 in
      let render_b = single_bit_cdc i.render_a ~build_mode ~dst_clock:i.clock_b in
      let frame_parity_a =
        single_bit_cdc i.frame_parity_b ~build_mode ~dst_clock:i.clock_a
      in
      { a; b; render_b; frame_parity_a }
    in
    let module H = Hierarchy.In_scope (I) (O) in
    fun scope i -> H.hierarchical ~name:"vram" ~scope f i
  ;;
end

let bank_sel_bits = 4

module Bank_setting = struct
  type 'a t =
    { hi : 'a [@bits bank_sel_bits]
    ; lo : 'a [@bits bank_sel_bits]
    }
  [@@deriving hardcaml]

  let of_word' (type a) (module C : Comb.S with type t = a) w =
    let open C in
    let hi, lo = split_in_half_msb w in
    { hi; lo } |> map2 _ port_widths ~f:(fun x width -> sel_bottom x ~width)
  ;;

  let of_word = of_word' (module Signal)

  let default_bits =
    of_word'
      (module Bits)
      (Mem_conventions.Banks.set_default |> U16.to_int |> Bits.of_unsigned_int ~width:16)
  ;;

  let default = map default_bits ~f:of_bits
  let to_word { hi; lo } = uextend hi ~width:8 @: uextend lo ~width:8

  let update { hi; lo } ~new_data =
    let keep_hi = no_bits_set (sel_top new_data ~width:8) in
    let keep_lo = no_bits_set (sel_bottom new_data ~width:8) in
    let new_ = of_word new_data in
    { hi = mux2 keep_hi hi new_.hi; lo = mux2 keep_lo lo new_.lo }
  ;;

  (* compare before selecting, as the select is on the worst timing path *)
  let addr_in_bank { hi; lo } ~addr n =
    mux
      (sel_top addr ~width:2)
      [ of_bool (n = 0); lo ==:. n; hi ==:. n; of_bool (n = 0xF) ]
  ;;
end

module Memory_banks = struct
  type 'a t =
    { x0 : 'a
    ; x1 : 'a
    ; x2 : 'a
    ; x3 : 'a
    ; x4 : 'a
    ; x5 : 'a
    ; x6 : 'a
    ; x7 : 'a
    ; x8 : 'a
    ; x9 : 'a
    ; xa : 'a
    ; xb : 'a
    ; (* no c/d/e *)
      xf : 'a
    }
  [@@deriving hardcaml]

  let number =
    { x0 = 0x0
    ; x1 = 0x1
    ; x2 = 0x2
    ; x3 = 0x3
    ; x4 = 0x4
    ; x5 = 0x5
    ; x6 = 0x6
    ; x7 = 0x7
    ; x8 = 0x8
    ; x9 = 0x9
    ; xa = 0xA
    ; xb = 0xB
    ; xf = 0xF
    }
  ;;
end

module Enables = struct
  type 'a t =
    { memory_banks : 'a Memory_banks.t
    ; vram : 'a Vram.Enables.t
    ; ppu_render : 'a
    ; mapper : 'a
    ; buttons : 'a
    ; switches : 'a
    ; keyboard : 'a
    ; keyboard_send : 'a
    ; log : 'a
    }
  [@@deriving hardcaml]

  let decode_addr ~addr ~bank_setting =
    let bank_is = Bank_setting.addr_in_bank bank_setting ~addr in
    let offset = drop_top addr ~width:2 in
    let hw_reg u16 = bank_is 0 &: (offset ==:. U16.to_int u16) in
    let mapper = hw_reg Mem_conventions.mapper_reg in
    let buttons = hw_reg Mem_conventions.buttons_reg in
    let switches = hw_reg Mem_conventions.switches_reg in
    let keyboard = hw_reg Mem_conventions.keyboard_reg in
    let keyboard_send = hw_reg Mem_conventions.keyboard_send_reg in
    let log = hw_reg Mem_conventions.log_reg in
    let bank_0_reg = mapper |: buttons |: switches |: keyboard |: keyboard_send |: log in
    let vram_bank = bank_is Mem_conventions.Banks.vram in
    let memory_banks =
      let basic = Memory_banks.map Memory_banks.number ~f:bank_is in
      { basic with x0 = basic.x0 &: ~:bank_0_reg }
    in
    let left_tile_bank = bank_is Mem_conventions.Banks.screen_left in
    let right_tile_bank = bank_is Mem_conventions.Banks.screen_right in
    let graphics_bank = vram_bank |: left_tile_bank |: right_tile_bank in
    let ppu_render = graphics_bank &: (offset ==: ones 14) in
    let vram n = vram_bank &: (sel_top ~width:2 offset ==:. n) in
    { memory_banks
    ; vram =
        { left_tile = left_tile_bank &: (offset <>: ones 14)
        ; right_tile = right_tile_bank &: (offset <>: ones 14)
        ; bg_graphics = vram 0
        ; fg_graphics = vram 1
        ; font = vram 2
        ; palette = vram 3
        }
    ; ppu_render
    ; mapper
    ; buttons
    ; switches
    ; keyboard
    ; keyboard_send
    ; log
    }
  ;;

  let create ~addr ~bank_setting ~enable =
    map (decode_addr ~addr ~bank_setting) ~f:(fun x -> x &: enable)
  ;;
end

module From_ppu = struct
  type 'a t =
    { addr : 'a Vram.Addr.t
    ; frame_parity : 'a
    }
  [@@deriving hardcaml]
end

module To_ppu = struct
  type 'a t =
    { render_enable : 'a
    ; data : 'a Vram.Data.t
    }
  [@@deriving hardcaml]
end

module Board_input = struct
  module Buttons = struct
    type 'a t =
      { u : 'a
      ; d : 'a
      ; l : 'a
      ; r : 'a
      ; c : 'a
      }
    [@@deriving hardcaml]

    let encode { u; d; l; r; c } = concat_msb [ u; d; l; r; c ] |> uextend ~width:16
  end

  type 'a t =
    { buttons : 'a Buttons.t
    ; switches : 'a [@bits 16]
    ; ps2 : 'a Ps2.Pins.t [@rtlprefix "ps2$"]
    }
  [@@deriving hardcaml]
end

module I = struct
  type 'a t =
    { clocking : 'a Clocking.t
    ; request : 'a Mem.Request.t
    ; ppu_clock : 'a
    ; from_ppu : 'a From_ppu.t
    ; board_input : 'a Board_input.t
    ; log_ready : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { to_ppu : 'a To_ppu.t
    ; response : 'a Mem.Response.t
    ; ps2_drive : 'a Ps2.Drive.t [@rtlprefix "ps2_drive$"]
    ; log : 'a With_valid.t [@bits 16]
    }
  [@@deriving hardcaml]
end

let create =
  let f scope (i : _ I.t) : _ O.t =
    let build_mode : Build_mode.t =
      match Scope.flatten_design scope with
      | false -> Synthesis
      | true -> Simulation
    in
    let reg_spec = Clocking.to_spec i.clocking in
    let vram_addrs =
      Vram.Addr.map Vram.Addr.port_widths ~f:(fun width ->
        sel_bottom i.request.addr ~width)
    in
    let%hw.Bank_setting.Of_always bank_setting =
      Bank_setting.Of_always.reg
        reg_spec
        ~initialize_to:Bank_setting.default_bits
        ~clear_to:Bank_setting.default
    in
    let%hw_var render_enable = Always.Variable.reg reg_spec ~width:1 in
    let accept = wire 1 in
    let enables =
      Enables.create
        ~addr:i.request.addr
        ~bank_setting:(Bank_setting.Of_always.value bank_setting)
        ~enable:(i.request.enable &: accept)
    in
    let%hw.Enables.Of_signal prev_enables =
      Enables.Of_signal.reg reg_spec ~enable:accept enables
    in
    let%hw prev_enabled = reg reg_spec ~enable:accept i.request.enable in
    Always.(
      compile
        [ when_
            (enables.mapper &: i.request.write)
            [ Bank_setting.Of_always.assign
                bank_setting
                (Bank_setting.update
                   (Bank_setting.Of_always.value bank_setting)
                   ~new_data:i.request.data)
            ]
        ; when_
            (enables.ppu_render &: i.request.write)
            [ render_enable <-- any_bit_set i.request.data ]
        ]);
    let vram =
      Vram.create
        scope
        ~build_mode
        { clock_a = i.clocking.clock
        ; clock_b = i.ppu_clock
        ; addr_a = vram_addrs
        ; write_a = Vram.Enables.map enables.vram ~f:(fun en -> en &: i.request.write)
        ; data_in_a = Vram.Data.const i.request.data
        ; addr_b = i.from_ppu.addr
        ; render_a = render_enable.value
        ; frame_parity_b = i.from_ppu.frame_parity
        }
    in
    let memory_banks =
      let address = sel_bottom i.request.addr ~width:14 in
      Memory_banks.map2
        Memory_banks.port_names
        enables.memory_banks
        ~f:(fun name enable ->
          let scope = Scope.sub_scope scope name in
          let data, _ =
            Hardcaml_xilinx.True_dual_port_ram.create
              ~scope
              ~build_mode
              ~clock_a:i.clocking.clock
              ~clock_b:gnd
              ~clear_a:gnd
              ~clear_b:gnd
              ~port_a:
                { address
                ; data = i.request.data
                ; read_enable = enable &: ~:(i.request.write)
                ; write_enable = enable &: i.request.write
                }
              ~port_b:
                { address = zero 14
                ; data = zero 16
                ; read_enable = gnd
                ; write_enable = gnd
                }
              ~size:(Int.pow 2 14)
              ()
          in
          data)
    in
    let ps2 =
      Ps2.create
        scope
        { clocking = i.clocking
        ; pins = i.board_input.ps2
        ; send = enables.keyboard_send &: i.request.write
        ; send_byte = sel_bottom i.request.data ~width:8
        }
    in
    let keyboard =
      let event = ps2.event in
      Fifo.create
        ~capacity:16
        ~clocking:{ Clocking.clock = i.clocking.clock; clear = i.clocking.clear }
        ~wr:event.valid
        ~d:(event.extended @: event.release @: event.code)
        ~rd:(enables.keyboard &: i.request.write)
        ~underflow_check:true
        ~overflow_check:true
        ~showahead:true
        ~scope
        ()
    in
    (* blocks until the controller has taken the word *)
    let log, log_response =
      let write = enables.log &: i.request.write in
      let%hw log_data = reg reg_spec ~enable:write i.request.data in
      let%hw log_writing = reg reg_spec ~enable:accept write in
      let%hw log_taken =
        reg_fb reg_spec ~width:1 ~f:(fun taken ->
          mux2 accept gnd (taken |: (log_writing &: i.log_ready)))
      in
      ( { With_valid.valid = log_writing &: ~:log_taken; value = log_data }
      , { Mem.Response.data = zero 16; ready = ~:log_writing |: log_taken } )
    in
    let always_next_cycle data : _ Mem.Response.t = { data; ready = prev_enabled } in
    let responses : _ Mem.Response.t Enables.t =
      { memory_banks = Memory_banks.map memory_banks ~f:always_next_cycle
      ; vram = Vram.Enables.map vram.a ~f:always_next_cycle
      ; ppu_render = always_next_cycle (uextend vram.frame_parity_a ~width:16)
      ; mapper =
          always_next_cycle
            (Bank_setting.to_word (Bank_setting.Of_always.value bank_setting))
      ; buttons = always_next_cycle (Board_input.Buttons.encode i.board_input.buttons)
      ; switches = always_next_cycle i.board_input.switches
      ; keyboard =
          always_next_cycle (mux2 keyboard.empty (zero 16) (vdd @: zero 5 @: keyboard.q))
      ; keyboard_send = always_next_cycle (uextend ps2.sending ~width:16)
      ; log = log_response
      }
    in
    let%hw.Mem.Response.Of_signal selected =
      { With_valid.valid = ~:prev_enabled; value = { data = zero 16; ready = vdd } }
      :: (Enables.map2 prev_enables responses ~f:(fun valid value : _ With_valid.t2 ->
            { valid; value })
          |> Enables.to_list)
      |> Mem.Response.Of_signal.onehot_select
    in
    assign accept selected.ready;
    { to_ppu = { render_enable = vram.render_b; data = vram.b }
    ; response = { selected with ready = selected.ready &: prev_enabled }
    ; ps2_drive = ps2.drive
    ; log
    }
  in
  let module H = Hierarchy.In_scope (I) (O) in
  fun scope i -> H.hierarchical ~name:"mapper" ~scope f i
;;
