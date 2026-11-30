open! Core
open! Ints
open Async_log_kernel.Ppx_log_syntax

open struct
  let escape_char = Uart_conventions.escape_char
  let escaped_escape = Uart_conventions.escaped_escape
  let reset_char = Uart_conventions.reset_char
  let log_char = Uart_conventions.log_char

  module Command_char = Uart_conventions.Command_char
end

module Trace = struct
  type t =
    { pc : U16.t
    ; r1 : U16.t
    ; r2 : U16.t
    ; r3 : U16.t
    ; r4 : U16.t
    ; r5 : U16.t
    ; r6 : U16.t
    ; r7 : U16.t
    ; r8 : U16.t
    ; r9 : U16.t
    ; ra : U16.t
    ; rb : U16.t
    ; rc : U16.t
    ; rd : U16.t
    ; re : U16.t
    }
  [@@deriving sexp_of]

  let num_words = 0xF

  let of_array a =
    [%test_eq: int] (Array.length a) num_words;
    { pc = a.(0)
    ; r1 = a.(1)
    ; r2 = a.(2)
    ; r3 = a.(3)
    ; r4 = a.(4)
    ; r5 = a.(5)
    ; r6 = a.(6)
    ; r7 = a.(7)
    ; r8 = a.(8)
    ; r9 = a.(9)
    ; ra = a.(0xA)
    ; rb = a.(0xB)
    ; rc = a.(0xC)
    ; rd = a.(0xD)
    ; re = a.(0xE)
    }
  ;;
end

module Control_command = struct
  type _ t =
    | Reset : unit t
    | Write :
        { addr : U16.t
        ; len : U16.t
        ; get : int -> U16.t
        }
        -> unit t
    | Dump :
        { addr : U16.t
        ; len : U16.t
        }
        -> U16.t array t
    | Run : unit t
    | Break : unit t
    | Step : unit t
    | Trace : Trace.t t
end

module Control_functions = struct
  module type S = sig
    type t
    type 'a res

    val reset : t -> unit res
    val write' : t -> addr:U16.t -> len:U16.t -> get:(int -> U16.t) -> unit res
    val write : t -> addr:U16.t -> data:U16.t iarray -> unit res
    val dump : t -> addr:U16.t -> len:U16.t -> U16.t array res
    val run : t -> unit res
    val break : t -> unit res
    val step : t -> unit res
    val trace : t -> Trace.t res
  end

  module Make (I : sig
      type t
      type 'a res

      val send_command : t -> 'a Control_command.t -> 'a res
    end) : S with type t := I.t and type 'a res := 'a I.res = struct
    let reset t = I.send_command t Reset
    let write' t ~addr ~len ~get = I.send_command t (Write { addr; len; get })

    let write t ~addr ~data =
      write'
        t
        ~addr
        ~len:(U16.of_int_exn (Iarray.length data))
        ~get:(fun idx -> data.:(idx))
    ;;

    let dump t ~addr ~len = I.send_command t (Dump { addr; len })
    let run t = I.send_command t Run
    let break t = I.send_command t Break
    let step t = I.send_command t Step
    let trace t = I.send_command t Trace
  end
end

module Command_id : sig
  type t [@@deriving equal, sexp_of]

  val first : t
  val next : t -> t
  val of_char : char -> t or_null
end = struct
  type t = int [@@deriving equal]

  let first = 0
  let next t = (t + 1) % 128

  let to_string t =
    let n = 128 + t in
    sprintf "%02x" n
  ;;

  let sexp_of_t t = [%sexp (to_string t : string)]

  let of_char c =
    let n = Char.to_int c in
    if n >= 128 then This (n - 128) else Null
  ;;
end

module U16_reader : sig
  type t

  val create : unit -> t
  val add : t -> char -> U16.t or_null
  val reset : t -> unit
end = struct
  type t = { mutable hi : char or_null }

  let create () = { hi = Null }
  let reset t = t.hi <- Null

  let add t c =
    match t.hi with
    | This hi ->
      t.hi <- Null;
      let n = U16.of_int_exn ((Char.to_int hi lsl 8) lor Char.to_int c) in
      This n
    | Null ->
      t.hi <- This c;
      Null
  ;;
end

module In_progress_read = struct
  type t =
    { data : U16.t array
    ; reader : U16_reader.t
    ; pos : int
    ; callback : U16.t array -> unit
    }

  let next t =
    match t.pos >= Array.length t.data with
    | true ->
      t.callback t.data;
      Null
    | _ -> This t
  ;;

  let create ~len ~callback =
    let data = Array.create (U16.of_int_exn 0) ~len:(U16.to_int len) in
    next { data; reader = U16_reader.create (); pos = 0; callback }
  ;;

  let add t c =
    match U16_reader.add t.reader c with
    | Null -> This t
    | This n ->
      t.data.(t.pos) <- n;
      next { t with pos = t.pos + 1 }
  ;;
end

module Expected_output = struct
  module Kind = struct
    type t =
      | No_data of (unit -> unit)
      | Read of
          { len : U16.t
          ; callback : U16.t array -> unit
          }
  end

  type t =
    { id : Command_id.t
    ; kind : Kind.t
    }
end

type t =
  { emit : char -> unit
  ; mutable next_send_id : Command_id.t
  ; mutable next_char_escaped : bool
  ; mutable in_log : bool
  ; log_reader : U16_reader.t
  ; on_log : U16.t -> unit
  ; mutable current_read : In_progress_read.t or_null
  ; pending_resets : (unit -> unit) Queue.t
  ; pending_commands : Expected_output.t Queue.t
  }

let create ~emit ~on_log =
  { emit
  ; next_char_escaped = false
  ; in_log = false
  ; on_log
  ; next_send_id = Command_id.first
  ; log_reader = U16_reader.create ()
  ; current_read = Null
  ; pending_resets = Queue.create ()
  ; pending_commands = Queue.create ()
  }
;;

let handle_reset t =
  Queue.dequeue t.pending_resets |> Option.iter ~f:(fun f -> f ());
  t.current_read <- Null;
  t.next_char_escaped <- false;
  t.in_log <- false;
  U16_reader.reset t.log_reader
;;

let is_awaiting_reset t = not (Queue.is_empty t.pending_resets)

let handle_unescaped_char t c =
  match is_awaiting_reset t with
  | true -> ()
  | false ->
    (match t.in_log, t.current_read with
     | true, _ ->
       Or_null.iter (U16_reader.add t.log_reader c) ~f:(fun n ->
         t.in_log <- false;
         t.on_log n)
     | false, This x -> t.current_read <- In_progress_read.add x c
     | false, Null -> Or_null.iter (U16_reader.add t.log_reader c) ~f:t.on_log)
;;

let handle_command_ack t ~id =
  match is_awaiting_reset t with
  | true -> ()
  | false ->
    (match Queue.peek t.pending_commands with
     | None ->
       [%log.warn "got command response for unexpected command" (id : Command_id.t)]
     | Some pending ->
       (match [%equal: Command_id.t] pending.id id with
        | false ->
          [%log.warn
            "got command response for unexpected command"
              (id : Command_id.t)
              ~waiting_for_id:(pending.id : Command_id.t)]
        | true ->
          Queue.dequeue_and_ignore_exn t.pending_commands;
          (match pending.kind with
           | No_data ack -> ack ()
           | Read { len; callback } ->
             t.current_read <- In_progress_read.create ~len ~callback)))
;;

let handle_escaped_char t c =
  let is_ c' = [%equal: char] c' c in
  if is_ escaped_escape
  then handle_unescaped_char t escape_char
  else if is_ reset_char
  then handle_reset t
  else if is_ log_char
  then t.in_log <- true
  else (
    match Command_id.of_char c with
    | This id -> handle_command_ack t ~id
    | Null -> [%log.warn "unexpected escape character, ignoring" (c : char)])
;;

let handle_char t c =
  match Char.equal c escape_char with
  | true -> t.next_char_escaped <- true
  | false ->
    (match t.next_char_escaped with
     | true ->
       t.next_char_escaped <- false;
       handle_escaped_char t c
     | false -> handle_unescaped_char t c)
;;

let emit_escaped t c =
  t.emit escape_char;
  t.emit c
;;

let emit t c =
  match [%equal: char] c escape_char with
  | true -> emit_escaped t escaped_escape
  | false -> t.emit c
;;

let emit_u16 t n =
  let n = U16.to_int n in
  let hi = n lsr 8 in
  let lo = n land 0xFF in
  emit t (Char.of_int_exn hi);
  emit t (Char.of_int_exn lo)
;;

let emit_command t c = emit t (Command_char.to_char c)

let send_command (type a) t (command : a Control_command.t) ~(f : a -> unit) =
  let expect kind =
    let id = t.next_send_id in
    t.next_send_id <- Command_id.next t.next_send_id;
    Queue.enqueue t.pending_commands { id; kind }
  in
  let expect_ack f = expect (No_data f) in
  match command with
  | Reset ->
    emit_escaped t reset_char;
    Queue.enqueue t.pending_resets f;
    Queue.clear t.pending_commands;
    (* The hardware restarts its ids as soon as it sees the reset, so commands sent before
       the reset is echoed back must already use the fresh ids. *)
    t.next_send_id <- Command_id.first
  | Write { addr; len; get } ->
    expect_ack f;
    emit_command t Write;
    emit_u16 t addr;
    emit_u16 t len;
    for idx = 0 to U16.to_int len - 1 do
      emit_u16 t (get idx)
    done
  | Dump { addr; len } ->
    expect (Read { len; callback = f });
    emit_command t Dump;
    emit_u16 t addr;
    emit_u16 t len
  | Run ->
    expect_ack f;
    emit_command t Run
  | Break ->
    expect_ack f;
    emit_command t Break
  | Step ->
    expect_ack f;
    emit_command t Step
  | Trace ->
    expect
      (Read
         { len = U16.of_int_exn Trace.num_words
         ; callback = (fun a -> f (Trace.of_array a))
         });
    emit_command t Trace
;;

include Control_functions.Make (struct
    type nonrec t = t
    type 'a res = f:('a -> unit) -> unit

    let send_command = send_command
  end)
