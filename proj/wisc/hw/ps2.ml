open! Core
open! Hardcaml
open! Signal

module Event = struct
  type 'a t =
    { valid : 'a
    ; code : 'a [@bits 8]
    ; release : 'a (* preceded by F0 *)
    ; extended : 'a (* preceded by E0 (or E1) *)
    }
  [@@deriving hardcaml]

  (* 0x8000 | extended << 9 | release << 8 | code, as the mapper presents it *)
  let to_word { valid; code; release; extended } =
    concat_msb [ valid; zero 5; extended; release; code ]
  ;;
end

module Pins = struct
  type 'a t =
    { clock : 'a
    ; data : 'a
    }
  [@@deriving hardcaml]
end

module Drive = struct
  (* open-drain: we only ever pull a line low, otherwise release it to its pull-up *)
  type 'a t =
    { clock_low : 'a
    ; data_low : 'a
    }
  [@@deriving hardcaml]
end

module I = struct
  type 'a t =
    { clocking : 'a Clocking.t
    ; pins : 'a Pins.t
    ; send : 'a (* pulse: send [send_byte] to the device *)
    ; send_byte : 'a [@bits 8]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { event : 'a Event.t
    ; drive : 'a Drive.t
    ; sending : 'a
    }
  [@@deriving hardcaml]
end

module Tx_state = struct
  type t =
    | Idle
    | Inhibit (* clock held low >= 100us *)
    | Request (* data low (start bit), clock released: wait for the device to clock *)
    | Bits
  [@@deriving compare ~localize, enumerate, sexp_of]
end

let clocks_per_us = 50 (* the ~49.9MHz cpu clock; Clockgen would be a dependency cycle *)

(* Device to host: start bit, 8 data bits lsb first, odd parity, stop bit, sampled on the
   falling edges of the device-driven clock. Host to device: hold the clock low, then pull
   data low and release the clock; the device clocks out 11 edges, we present a bit after
   each falling edge (8 data, parity, stop) and it acks on the last. *)
let create _scope (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Clocking.to_spec i.clocking in
  let sync x =
    Clocking.Cdc.reg_no_clear_with_async_reg_annotation
      ~num_additional_pipeline_stages:1
      i.clocking
      x
  in
  let ps2_clock = sync i.pins.clock in
  let ps2_data = sync i.pins.data in
  (* the clock only counts as changed once it's been stable for 8 cycles *)
  let history = Variable.reg spec ~width:8 in
  let clock = Variable.reg spec ~width:1 ~clear_to:vdd in
  let falling = Variable.wire ~default:gnd () in
  (* receive *)
  let bits = Variable.reg spec ~width:11 in
  let count = Variable.reg spec ~width:4 in
  let idle = Variable.reg spec ~width:16 in
  let byte = Variable.wire ~default:(zero 8) () in
  let byte_valid = Variable.wire ~default:gnd () in
  let new_bits = ps2_data @: msbs bits.value in
  (* transmit *)
  let tx = State_machine.create (module Tx_state) spec in
  let tx_bits = Variable.reg spec ~width:10 in
  let tx_count = Variable.reg spec ~width:4 in
  let timer = Variable.reg spec ~width:20 in
  let clock_low = Variable.reg spec ~width:1 in
  let data_low = Variable.reg spec ~width:1 in
  let present_next_bit =
    proc
      [ data_low <-- ~:(lsb tx_bits.value)
      ; tx_bits <-- vdd @: msbs tx_bits.value
      ; tx_count <-- tx_count.value +:. 1
      ]
  in
  compile
    [ history <-- lsbs history.value @: ps2_clock
    ; when_ (history.value ==:. 0xFF) [ clock <-- vdd ]
    ; when_
        (history.value ==:. 0)
        [ when_ clock.value [ falling <-- vdd ]; clock <-- gnd ]
    ; timer <-- timer.value +:. 1
    ; tx.switch
        [ ( Idle
          , [ clock_low <-- gnd
            ; data_low <-- gnd
            ; when_
                i.send
                [ (* d0..d7, odd parity, stop *)
                  tx_bits
                  <-- (vdd @: ~:(reduce ~f:( ^: ) (bits_lsb i.send_byte)) @: i.send_byte)
                ; tx_count <--. 0
                ; timer <--. 0
                ; clock_low <-- vdd
                ; tx.set_next Inhibit
                ]
            ] )
        ; ( Inhibit
          , [ when_
                (timer.value ==:. 150 * clocks_per_us)
                [ data_low <-- vdd; clock_low <-- gnd; timer <--. 0; tx.set_next Request ]
            ] )
        ; ( Request
          , [ when_ falling.value [ present_next_bit; timer <--. 0; tx.set_next Bits ] ] )
        ; ( Bits
          , [ when_
                falling.value
                [ timer <--. 0
                ; if_ (tx_count.value ==:. 10) [ data_low <-- gnd; tx.set_next Idle ]
                  @@ else_ [ present_next_bit ]
                ]
            ] )
        ]
    ; (* the device should clock within ~15ms: give up rather than hang *)
      when_
        (~:(tx.is Idle) &: (timer.value ==:. (1 lsl 20) - 1))
        [ clock_low <-- gnd; data_low <-- gnd; tx.set_next Idle ]
    ; if_
        (~:(tx.is Idle))
        [ count <--. 0; idle <--. 0 ]
      @@ elif
           falling.value
           [ idle <--. 0
           ; bits <-- new_bits
           ; if_
               (count.value ==:. 10)
               [ count <--. 0
               ; (* new_bits: stop, parity, d7..d0, start *)
                 when_
                   (msb new_bits
                    &: ~:(lsb new_bits)
                    &: (new_bits.:[9, 1] |> bits_lsb |> reduce ~f:( ^: )))
                   [ byte <-- new_bits.:[8, 1]; byte_valid <-- vdd ]
               ]
             @@ else_ [ count <-- count.value +:. 1 ]
           ]
      @@ else_
           [ (* a gap of ~1.3ms mid-byte means we lost sync: start again *)
             idle <-- idle.value +:. 1
           ; when_ (idle.value ==:. 0xFFFF) [ count <--. 0; idle <--. 0 ]
           ]
    ];
  (* strip the F0 (release) and E0/E1 (extended) prefixes into flags on the next byte *)
  let release = Variable.reg spec ~width:1 in
  let extended = Variable.reg spec ~width:1 in
  let event_valid = Variable.wire ~default:gnd () in
  let is_release = byte.value ==:. 0xF0 in
  let is_extended = byte.value ==:. 0xE0 |: (byte.value ==:. 0xE1) in
  compile
    [ when_
        byte_valid.value
        [ if_ is_release [ release <-- vdd ]
          @@ elif is_extended [ extended <-- vdd ]
          @@ else_ [ event_valid <-- vdd; release <-- gnd; extended <-- gnd ]
        ]
    ];
  { event =
      { valid = event_valid.value
      ; code = byte.value
      ; release = release.value
      ; extended = extended.value
      }
  ; drive = { clock_low = clock_low.value; data_low = data_low.value }
  ; sending = ~:(tx.is Idle)
  }
;;
