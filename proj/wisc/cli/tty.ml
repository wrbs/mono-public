open! Core
open! Async

let configure_tty (tio : Unix.Terminal_io.t) ~baud =
  (* Raw mode, input side: pass every received byte through unchanged. *)
  let tio =
    { tio with
      c_ignbrk = true (* ignore break conditions *)
    ; c_brkint = false (* don't send SIGINT on break *)
    ; c_istrip = false (* keep bit 7 *)
    ; c_inlcr = false (* don't change NL to CR *)
    ; c_igncr = false (* don't drop CR *)
    ; c_icrnl = false (* don't change CR to NL *)
    ; c_ixon = false (* no XON/XOFF flow control on output *)
    ; c_ixoff = false (* no XON/XOFF flow control on input *)
    }
  in
  (* Raw mode, output side: send bytes exactly as written. *)
  let tio = { tio with c_opost = false } in
  (* Raw mode, line discipline: no echo, no line buffering, no signals. *)
  let tio =
    { tio with c_echo = false; c_echonl = false; c_icanon = false; c_isig = false }
  in
  (* Framing *)
  let tio =
    { tio with
      c_csize = 8
    ; c_parenb = true
    ; c_parodd = false (* even parity *)
    ; c_cstopb = 1
    }
  in
  (* Parity checking on received bytes: drop any byte that fails. *)
  let tio = { tio with c_inpck = true; c_ignpar = true; c_parmrk = false } in
  (* Line control: enable the receiver and ignore modem lines like DCD. *)
  let tio = { tio with c_cread = true; c_clocal = true } in
  (* Baud rate. *)
  let tio = { tio with c_ibaud = baud; c_obaud = baud } in
  (* Read behaviour: block until at least 1 byte is ready, with no timeout *)
  { tio with c_vmin = 1; c_vtime = 0 }
;;

let create port ~baud =
  let%bind fd = Unix.openfile port ~mode:[ `Rdwr; `Nonblock; `Noctty ] in
  let%bind tio = Unix.Terminal_io.tcgetattr fd in
  let raw_tio = configure_tty tio ~baud in
  let%map () = Unix.Terminal_io.tcsetattr raw_tio fd ~mode:TCSAFLUSH in
  Reader.create fd, Writer.create fd
;;
