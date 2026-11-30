open! Core
open! Async
open! Wisc

type t =
  { inner : Driver.t
  ; flushed : unit -> unit Deferred.t
  }

let flushed t = t.flushed ()

let run_command' inner command =
  let ivar = Ivar.create () in
  Driver.send_command inner command ~f:(fun res -> Ivar.fill_exn ivar res);
  Ivar.read ivar
;;

let run_command t command = run_command' t.inner command

include Driver.Control_functions.Make (struct
    type nonrec t = t
    type 'a res = 'a Deferred.t

    let send_command = run_command
  end)

let create_exn ~tty_path =
  let%bind reader, writer = Tty.create tty_path ~baud:Wisc.Uart_conventions.baud in
  let pending_output = Queue.create () in
  let output_pipe, output_writer = Pipe.create () in
  let inner =
    Driver.create
      ~emit:(fun c -> Writer.write_char writer c)
      ~on_log:(fun n -> Queue.enqueue pending_output n)
  in
  let reset_complete = run_command' inner Reset in
  Deferred.upon
    (Deferred.any [ Writer.close_finished writer; Reader.close_finished reader ])
    (fun () -> Pipe.close output_writer);
  let main_loop () =
    let%bind () =
      Reader.pipe reader
      |> Pipe.iter' ~flushed:When_value_processed ~f:(fun from_fpga ->
        Queue.iter from_fpga ~f:(fun s ->
          String.iter s ~f:(fun c -> Driver.handle_char inner c));
        match Queue.is_empty pending_output with
        | true -> return ()
        | false -> Pipe.transfer_in output_writer ~from:pending_output)
    in
    Deferred.all_unit [ Writer.close writer; Reader.close reader ]
  in
  don't_wait_for (main_loop ());
  let%map () = reset_complete in
  let flushed () = Writer.flushed writer in
  let t = { inner; flushed } in
  t, ~output:output_pipe
;;

let command =
  Command.async ~summary:"driver"
  @@
  let%map_open.Command tty_path =
    flag_optional_with_default_doc_string
      "tty"
      string
      [%to_string: string]
      ~default:"/dev/ttyUSB1"
      ~doc:"(path) tty to connect to"
  and asm_path = anon ("ASM_PATH" %: string)
  and execution_time =
    flag
      "execution-time"
      (required Time_ns.Span.arg_type)
      ~doc:"(span) approx how long to run for before printing trace"
  in
  fun () ->
    let%bind asm = Reader.file_contents asm_path in
    let data = Wisc_asm.assemble asm in
    let%bind driver, ~output = create_exn ~tty_path in
    Pipe.iter_without_pushback output ~f:(fun word ->
      prerr_string (U16.Hex.to_string word))
    |> don't_wait_for;
    let%bind () = write driver ~addr:(U16.of_int_exn 0) ~data in
    let%bind () = run driver in
    let%bind () = Clock_ns.after execution_time in
    let%map trace = trace driver in
    print_endline (Expectree.sexp_to_string [%sexp (trace : Driver.Trace.t)])
;;
