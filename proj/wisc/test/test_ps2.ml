open! Core
open! Hardcaml
open! Wisc_hw
module Sim = Cyclesim.With_interface (Ps2.I) (Ps2.O)

let half_period = 40 (* cycles: much faster than a real keyboard, plenty for the filter *)

(* The bus: open-drain lines with pull-ups, so a line is high unless either side pulls it
   low. [device_clock] / [device_data] are what the simulated device leaves the lines at. *)
let create () =
  let sim = Sim.create (Ps2.create (Scope.create ~flatten_design:true ())) in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs ~clock_edge:Before sim in
  let device_clock = ref true
  and device_data = ref true in
  let events = Queue.create () in
  let cycle () =
    i.pins.clock := Bits.of_bool (!device_clock && not (Bits.to_bool !(o.drive.clock_low)));
    i.pins.data := Bits.of_bool (!device_data && not (Bits.to_bool !(o.drive.data_low)));
    Cyclesim.cycle sim;
    if Bits.to_bool !(o.event.valid)
    then
      Queue.enqueue
        events
        ( Bits.to_unsigned_int !(o.event.code)
        , Bits.to_bool !(o.event.release)
        , Bits.to_bool !(o.event.extended) )
  in
  let wait n =
    for _ = 1 to n do
      cycle ()
    done
  in
  let line_data () = Bits.to_bool !(i.pins.data) in
  ~i, ~o, ~device_clock, ~device_data, ~events, ~wait, ~line_data
;;

let print_events events =
  Queue.iter events ~f:(fun (code, release, extended) ->
    printf
      "%02x%s%s\n"
      code
      (if release then " release" else "")
      (if extended then " extended" else ""))
;;

let send_frame ~device_clock ~device_data ~wait byte ~parity =
  let frame = (false :: List.init 8 ~f:(fun b -> (byte lsr b) land 1 = 1)) @ [ parity; true ] in
  List.iter frame ~f:(fun bit ->
    device_data := bit;
    wait (half_period / 2);
    device_clock := false;
    wait half_period;
    device_clock := true;
    wait (half_period / 2));
  device_data := true;
  wait (5 * half_period)
;;

let odd_parity byte = Int.popcount byte % 2 = 0

(* drive [bytes] as a keyboard would *)
let run ?(corrupt_parity_of = -1) bytes =
  let ~i:_, ~o:_, ~device_clock, ~device_data, ~events, ~wait, ~line_data:_ = create () in
  wait 50;
  List.iteri bytes ~f:(fun idx byte ->
    let parity = odd_parity byte in
    let parity = if idx = corrupt_parity_of then not parity else parity in
    send_frame ~device_clock ~device_data ~wait byte ~parity);
  print_events events
;;

let%expect_test "press and release, extended keys" =
  run [ 0x1C; 0xF0; 0x1C; 0xE0; 0x75; 0xE0; 0xF0; 0x75; 0x12 ];
  [%expect
    {|
    1c
    1c release
    75 extended
    75 release extended
    12
    |}]
;;

let%expect_test "a byte with bad parity is dropped" =
  run ~corrupt_parity_of:1 [ 0x1C; 0x32; 0x21 ];
  [%expect
    {|
    1c
    21
    |}]
;;

let%expect_test "sending a command, then receiving the acknowledge" =
  let ~i, ~o, ~device_clock, ~device_data, ~events, ~wait, ~line_data = create () in
  wait 50;
  i.send := Bits.vdd;
  i.send_byte := Bits.of_unsigned_int ~width:8 0xF4;
  wait 1;
  i.send := Bits.gnd;
  (* the host holds the clock low, then requests to send: data low, clock released *)
  let waited = ref 0 in
  while line_data () || Bits.to_bool !(o.drive.clock_low) do
    wait 1;
    incr waited
  done;
  printf "request after %dus\n" (!waited / 50);
  (* the device clocks 10 bits in, sampling on rising edges, then acks on the 11th *)
  (* (not List.init: its order of evaluation isn't specified) *)
  let bits = Array.create ~len:11 false in
  for n = 0 to 10 do
    wait half_period;
    device_clock := false;
    if n = 10 then device_data := false;
    wait half_period;
    device_clock := true;
    bits.(n) <- line_data ();
    if n = 10 then device_data := true
  done;
  let bits = Array.to_list bits in
  let byte =
    List.take bits 8 |> List.foldi ~init:0 ~f:(fun i acc b -> acc lor (Bool.to_int b lsl i))
  in
  printf
    "device got %02x parity %b stop %b, sending %b\n"
    byte
    (List.nth_exn bits 8)
    (List.nth_exn bits 9)
    (Bits.to_bool !(o.sending));
  (* the device answers FA *)
  wait 200;
  send_frame ~device_clock ~device_data ~wait 0xFA ~parity:(odd_parity 0xFA);
  print_events events;
  [%expect {|
    request after 150us
    device got f4 parity false stop true, sending false
    fa
    |}]
;;
