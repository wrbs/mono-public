open! Core
open! Hardcaml

type 'a t =
  { data : 'a
  ; valid : 'a
  ; ready : 'a
  }
[@@deriving hardcaml]

(** [fifo_capacity] (default 16) is the receive fifo's size.

    [rts_when_used]: hardware flow control. When given, RTS goes high (asking the host to
    stop, as the FTDI's CTS# is active low) once the fifo holds that many entries; the
    host also needs [stty crtscts]. Otherwise (the default) RTS is held low and there's no
    flow control.

    UNVERIFIED: on the Nexys A7 over usbip, with crtscts on the host never sent anything,
    with either polarity and with this on E5 (the hobby boards pin map) or D3. *)
val create
  :  ?fifo_capacity:int
  -> ?rts_when_used:int
  -> Hardcaml_hobby_boards.Board.t
  -> clocking:Signal.t Clocking.t
  -> host_uart:Signal.t t * wire_board_uart:(Signal.t t -> unit)
