open! Core
open! Hardcaml
open! Wisc
module Uart_escape_handler = Wisc_hw.Uart_escape_handler
module Sim = Cyclesim.With_interface (Uart_escape_handler.I) (Uart_escape_handler.O)

let escape_char = Char.to_int Uart_conventions.escape_char
let escaped_escape = Char.to_int Uart_conventions.escaped_escape
let log_char = Char.to_int Uart_conventions.log_char

let encode ~escape b =
  if escape
  then [ escape_char; b ]
  else if b = escape_char
  then [ escape_char; escaped_escape ]
  else [ b ]
;;

(* Random [to_host] bytes, log words and uart stalls, with [multi_byte_message] flipping
   now and then. Checks:
   - without the log bytes, the output is the encoded [to_host] bytes;
   - the log bytes are the words in order, each unbroken by [to_host] bytes;
   - a word is marked with an escaped [log_char] iff it starts once a [to_host] byte has
     gone out with [multi_byte_message] high, and before it goes low. *)
let run ~seed =
  let rand = Random.State.make [| seed |] in
  let byte () =
    match Random.State.int rand 4 with
    | 0 -> escape_char
    | 1 -> log_char
    | _ -> Random.State.int rand 256
  in
  let to_host = List.init 1000 ~f:(fun _ -> byte (), Random.State.bool rand) in
  let logs = List.init 300 ~f:(fun _ -> (byte () lsl 8) lor byte ()) in
  let sim =
    Sim.create (Uart_escape_handler.create (Scope.create ~flatten_design:true ()))
  in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs ~clock_edge:Before sim in
  let to_host_left = Queue.of_list to_host
  and logs_left = Queue.of_list logs in
  let to_host_out = Queue.create ()
  and log_out = Queue.create () in
  let window = ref false
  and escape_logs = ref false
  and follow_up = ref false
  and idle = ref 0
  and index = ref 0 in
  for _ = 1 to 100_000 do
    if Random.State.int rand 50 = 0 then window := not !window;
    let next = if !idle > 0 then None else Queue.peek to_host_left in
    let log = Queue.peek logs_left in
    i.multi_byte_message := Bits.of_bool !window;
    i.to_host.valid := Bits.of_bool (Option.is_some next);
    i.to_host.data
    := Bits.of_unsigned_int ~width:8 (Option.value_map next ~default:0 ~f:fst);
    i.escape_output := Bits.of_bool (Option.value_map next ~default:false ~f:snd);
    i.log.valid := Bits.of_bool (Option.is_some log);
    i.log.value := Bits.of_unsigned_int ~width:16 (Option.value log ~default:0);
    i.from_host_raw.ready := Bits.of_bool (Random.State.int rand 4 <> 0);
    Cyclesim.cycle sim;
    let sent = Option.is_some next && Bits.to_bool !(o.from_host.ready) in
    if Bits.to_bool !(o.to_host_raw.valid)
    then (
      let b = Bits.to_unsigned_int !(o.to_host_raw.data) in
      (* [to_host] bytes: the one sent as it's taken, and an escape's second byte *)
      (match sent || !follow_up with
       | true ->
         follow_up := sent && b = escape_char;
         Queue.enqueue to_host_out b
       | false -> Queue.enqueue log_out (b, !escape_logs, !index));
      incr index);
    if sent
    then (
      Queue.dequeue_and_ignore_exn to_host_left;
      idle := Random.State.int rand 4)
    else idle := Int.max 0 (!idle - 1);
    if Option.is_some log && Bits.to_bool !(o.log_ready)
    then Queue.dequeue_and_ignore_exn logs_left;
    escape_logs := !window && (!escape_logs || sent)
  done;
  let to_host_intact =
    [%equal: int list]
      (Queue.to_list to_host_out)
      (List.concat_map to_host ~f:(fun (b, escape) -> encode ~escape b))
  in
  let words = ref []
  and marked_correctly = ref true
  and unbroken = ref true
  and marked = ref 0 in
  let rec decode = function
    | [] -> ()
    | (e, escape_logs, start) :: (l, _, _) :: rest when e = escape_char && l = log_char ->
      incr marked;
      if not escape_logs then marked_correctly := false;
      word rest ~start ~len:2
    | (_, escape_logs, start) :: _ as bytes ->
      if escape_logs then marked_correctly := false;
      word bytes ~start ~len:0
  and word bytes ~start ~len =
    let byte = function
      | (e, _, _) :: (x, _, idx) :: rest when e = escape_char && x = escaped_escape ->
        escape_char, idx, rest
      | (b, _, idx) :: rest -> b, idx, rest
      | [] -> raise_s [%message "log ended mid word"]
    in
    let hi, _, bytes' = byte bytes in
    let lo, last, rest = byte bytes' in
    let len = len + (List.length bytes - List.length rest) in
    if last - start + 1 <> len then unbroken := false;
    words := ((hi lsl 8) lor lo) :: !words;
    decode rest
  in
  decode (Queue.to_list log_out);
  let logs_intact = [%equal: int list] (List.rev !words) logs in
  print_s
    [%message
      (to_host_intact : bool)
        (logs_intact : bool)
        ~unbroken:(!unbroken : bool)
        ~marked_correctly:(!marked_correctly : bool)
        ~marked:(!marked : int)
        ~raw:(List.length logs - !marked : int)]
;;

let%expect_test "to_host bytes and log words interleave" =
  List.iter [ 1; 2; 3 ] ~f:(fun seed -> run ~seed);
  [%expect {|
    ((to_host_intact true) (logs_intact true) (unbroken true)
     (marked_correctly true) (marked 123) (raw 177))
    ((to_host_intact true) (logs_intact true) (unbroken true)
     (marked_correctly true) (marked 146) (raw 154))
    ((to_host_intact true) (logs_intact true) (unbroken true)
     (marked_correctly true) (marked 138) (raw 162))
    |}]
;;
