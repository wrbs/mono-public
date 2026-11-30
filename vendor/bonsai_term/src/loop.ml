open! Core
open Bonsai
open Async

let rec run_driver_until_exit_result driver =
  let%bind (`Frame_painted finish_frame) = Driver.compute_frame driver in
  match%bind finish_frame with
  | `Frame_finished (Exit exit) -> return (Ok exit)
  | `Frame_finished Incoming_events_pipe_closed ->
    return (Error `Incoming_events_pipe_closed)
  | `Frame_finished Continue -> run_driver_until_exit_result driver [@tail]
;;

let incoming_events_pipe_closed_error =
  [%message
    "Bonsai Term app was closed early. The stdin to the app was closed. If you are \
     writing a test, consider using the bonsai_term_test library instead or \
     alternatively consider mocking out the ?reader, ?writer and ?for_mocking parameters \
     to [Bonsai_term.start]."]
;;

let run_driver_until_exit driver =
  match%bind run_driver_until_exit_result driver with
  | Ok exit -> Deferred.Or_error.return exit
  | Error `Incoming_events_pipe_closed ->
    Deferred.Or_error.error_s incoming_events_pipe_closed_error
;;

let start_driver_with_exit_result driver =
  Driver.compute_first_frame driver;
  let%bind result = run_driver_until_exit_result driver in
  Deferred.Or_error.return result
;;

let stitch (~view, ~handler) =
  let%arr.Bonsai view and handler in
  ~view, ~handler
;;

let with_driver
  ~dispose
  ~nosig
  ~mouse
  ~bpaste
  ~reader
  ~writer
  ~time_source
  ~for_mocking
  ~optimize
  ~target_frames_per_second
  ~instrumentation
  ~get_view_and_handler
  ~handle_incoming
  app
  f
  =
  Deferred.Or_error.try_with_join (fun () ->
    let start_params =
      Start_params.create_exn
        ~runtime_start_params:
          { Term_start_params.dispose; nosig; mouse; bpaste; reader; writer; for_mocking }
        ~time_source
        ~optimize
        ~target_frames_per_second
        ~get_view_and_handler
        ~handle_incoming
        ~app
        ~instrumentation
    in
    let%bind driver = Driver.create start_params (module Term_runtime) in
    let finally () = Driver.release driver in
    Monitor.protect (fun () -> f driver) ~finally)
;;

let start_with_custom_runtime
  ~runtime_start_params
  runtime
  ?time_source
  ?optimize
  ?target_frames_per_second
  ?instrumentation
  ~get_view_and_handler
  ~handle_incoming
  app
  =
  Deferred.Or_error.try_with_join (fun () ->
    let start_params =
      Start_params.create_exn
        ~runtime_start_params
        ~time_source
        ~optimize
        ~target_frames_per_second
        ~get_view_and_handler
        ~handle_incoming
        ~app
        ~instrumentation
    in
    let%bind.Deferred driver = Driver.create start_params runtime in
    Driver.compute_first_frame driver;
    let _finished : 'exit Deferred.Or_error.t =
      (* NOTE: We ignored the finished ['exit] here, when using `start_with_driver` the
         intent is to isntead use [Driver.finished] instead. *)
      Monitor.protect
        (fun () -> run_driver_until_exit driver)
        ~finally:(fun () -> Driver.release driver)
    in
    Deferred.Or_error.return driver)
;;

let start_with_driver
  ?dispose
  ?nosig
  ?mouse
  ?bpaste
  ?reader
  ?writer
  ?time_source
  ?optimize
  ?target_frames_per_second
  ?for_mocking
  ?instrumentation
  ~get_view_and_handler
  ~handle_incoming
  app
  =
  let runtime_start_params =
    { Term_start_params.dispose; nosig; mouse; bpaste; reader; writer; for_mocking }
  in
  start_with_custom_runtime
    ~runtime_start_params
    (module Term_runtime)
    ?time_source
    ?optimize
    ?target_frames_per_second
    ?instrumentation
    ~get_view_and_handler
    ~handle_incoming
    app
;;

let start_with_exit_result
  ?dispose
  ?nosig
  ?mouse
  ?bpaste
  ?reader
  ?writer
  ?time_source
  ?optimize
  ?target_frames_per_second
  ?for_mocking
  ?instrumentation
  app
  =
  with_driver
    ~dispose
    ~nosig
    ~mouse
    ~bpaste
    ~reader
    ~writer
    ~time_source
    ~optimize
    ~target_frames_per_second
    ~for_mocking
    ~instrumentation
    ~get_view_and_handler:Fn.id
    ~handle_incoming:(fun _ incoming -> Nothing.unreachable_code incoming)
    (fun ~exit ~dimensions graph -> stitch (app ~exit ~dimensions graph))
    start_driver_with_exit_result
;;

let start_with_exit
  ?dispose
  ?nosig
  ?mouse
  ?bpaste
  ?reader
  ?writer
  ?time_source
  ?optimize
  ?target_frames_per_second
  ?for_mocking
  ?instrumentation
  app
  =
  let open Deferred.Or_error.Let_syntax in
  let%bind result =
    start_with_exit_result
      ?dispose
      ?nosig
      ?mouse
      ?bpaste
      ?reader
      ?writer
      ?time_source
      ?optimize
      ?target_frames_per_second
      ?for_mocking
      ?instrumentation
      app
  in
  match result with
  | Ok exit -> return exit
  | Error `Incoming_events_pipe_closed ->
    Deferred.Or_error.error_s incoming_events_pipe_closed_error
;;

let make_app_exit_on_ctrlc app =
  let app ~exit ~dimensions (local_ graph) =
    let ~view, ~handler = app ~dimensions graph in
    let handler =
      let%arr.Bonsai handler in
      Default_exit_handler.ctrl_c_handler_wrapper ~on_ctrl_c:exit ~base_handler:handler
    in
    ~view, ~handler
  in
  app
;;

let start
  ?dispose
  ?nosig
  ?mouse
  ?bpaste
  ?reader
  ?writer
  ?time_source
  ?optimize
  ?target_frames_per_second
  ?for_mocking
  ?instrumentation
  app
  =
  start_with_exit
    ?dispose
    ?nosig
    ?mouse
    ?bpaste
    ?reader
    ?writer
    ?time_source
    ?optimize
    ?target_frames_per_second
    ?for_mocking
    ?instrumentation
    (make_app_exit_on_ctrlc app)
;;

module For_testing = struct
  let make_app_exit_on_ctrlc = make_app_exit_on_ctrlc
  let with_driver = with_driver
end

module For_other_bonsais = struct
  module Event_queue = Event_queue

  module Runtime = struct
    module type S = Runtime_intf.S
  end

  let start_with_custom_runtime = start_with_custom_runtime
end
