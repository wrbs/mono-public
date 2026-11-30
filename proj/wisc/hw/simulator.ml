open! Core
open! Hardcaml
open! Wisc

module Sim = struct
  include Cyclesim.With_interface (System.I) (System.O)

  type t = (Bits.t ref System.I.t, Bits.t ref System.O.t) Cyclesim.t
end

type t =
  { driver : Driver.t
  ; sim : Sim.t
  ; input : char Queue.t
  ; cycles_per_byte : int
  ; mutable input_wait : int
  ; mutable output_wait : int
  }

let cycle t =
  let i = Cyclesim.inputs t.sim in
  (* sample the handshake as seen during the cycle, not after the edge *)
  let o = Cyclesim.outputs ~clock_edge:Before t.sim in
  let () =
    match t.input_wait > 0, Queue.peek t.input with
    | true, _ | false, None ->
      i.from_host.valid := Bits.gnd;
      i.from_host.data := Bits.zero 8
    | false, Some c ->
      i.from_host.valid := Bits.vdd;
      i.from_host.data := Bits.of_char c
  in
  i.from_host.ready := Bits.of_bool (t.output_wait = 0);
  Cyclesim.cycle t.sim;
  t.input_wait <- Int.max 0 (t.input_wait - 1);
  t.output_wait <- Int.max 0 (t.output_wait - 1);
  let did_input = Bits.to_bool !(i.from_host.valid) && Bits.to_bool !(o.to_host.ready) in
  if did_input
  then (
    Queue.dequeue_and_ignore_exn t.input;
    t.input_wait <- t.cycles_per_byte);
  let did_output = Bits.to_bool !(o.to_host.valid) && Bits.to_bool !(i.from_host.ready) in
  if did_output
  then (
    t.output_wait <- t.cycles_per_byte;
    Driver.handle_char t.driver (Bits.to_char !(o.to_host.data)))
;;

let advance t ~cycles =
  for _ = 1 to cycles do
    cycle t
  done
;;

let create ?config ?(wrap = Fn.id) ?(cycles_per_byte = 0) () =
  let input = Queue.create () in
  let driver =
    Driver.create
      ~emit:(fun c -> Queue.enqueue input c)
      ~on_log:(fun n -> print_string (U16.Hex.to_string n))
  in
  let sim =
    Sim.create ?config (System.create (Scope.create ~flatten_design:true ())) |> wrap
  in
  { input; driver; sim; cycles_per_byte; input_wait = 0; output_wait = 0 }
;;

let run_command ?max_cycles t command =
  let max_cycles = Option.value max_cycles ~default:(10_000 * (1 + t.cycles_per_byte)) in
  let result = Set_once.create () in
  Driver.send_command t.driver command ~f:(fun res -> Set_once.set_exn result res);
  let rec loop = function
    | 0 ->
      raise_s
        [%message
          "Did not get command output after stepping for many cycles"
            ~cycles:(max_cycles : int)]
    | remaining ->
      (match Set_once.get result with
       | Some x -> x
       | None ->
         cycle t;
         loop (remaining - 1))
  in
  loop max_cycles
;;

include Driver.Control_functions.Make (struct
    type nonrec t = t
    type 'a res = 'a

    let send_command t command = run_command t command
  end)
