(* Tests for [State_rpc.Expert.implement_direct_for_tag_and_version] *)

open! Core
open! Async
open! Import
module Harness = Streaming_test_harness
module Streaming_initial_response = Rpc.State_rpc.Expert.Streaming_initial_response

[@@@alert "-expert_streaming_rpc"]

let unit_query_int_response_pipe_rpc name =
  Rpc.Pipe_rpc.create
    ~name
    ~version:1
    ~bin_query:bin_unit
    ~bin_response:bin_int
    ~bin_error:Error.bin_t
    ()
;;

(* Raises on both rpc-level and user-level dispatch errors. *)
let dispatch_iter_exn rpc connection query ~f =
  Rpc.Pipe_rpc.dispatch_iter rpc connection query ~f
  >>| ok_exn
  >>| Result.map_error ~f:Error.to_exn
  >>| Result.ok_exn
;;

(* Prints each stream event. Additionally fills [closed] when the stream closes, if
   provided. *)
let print_events ?closed () (message : int Rpc.Pipe_rpc.Pipe_message.t)
  : Rpc.Pipe_rpc.Pipe_response.t
  =
  (match message with
   | Update i -> print_s [%message "update" ~_:(i : int)]
   | Closed reason ->
     Expect_test_helpers_core.print_s
       ~hide_positions:true
       ~hide_paths:true
       [%message "closed" ~_:(reason : [ `By_remote_side | `Error of Error.t ])];
     Option.iter closed ~f:(fun closed -> Ivar.fill_exn closed ()));
  Continue
;;

let write_int_update ?expected_result writer update =
  Harness.write_update ?expected_result bin_writer_int writer update
;;

module%test Expert_counting_pipe = struct
  let rpc =
    Rpc.Pipe_rpc.create
      ~name:"expert-counting-pipe"
      ~version:1
      ~bin_query:bin_int
      ~bin_response:bin_int
      ~bin_error:Error.bin_t
      ()
  ;;

  let implementation =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
      ~version:(Rpc.Pipe_rpc.version rpc)
      (fun () ~query_info:_ writer buf ~pos ~len:(_ : int) ->
         let query = Harness.read_bin_prot bin_int.reader buf ~pos in
         if query < 0
         then
           return
             (Harness.initial_response
                bin_writer_unit
                (Error (Error.of_string "negative")))
         else (
           List.init query ~f:Fn.id |> List.iter ~f:(fun i -> write_int_update writer i);
           Rpc.Pipe_rpc.Direct_stream_writer.close writer;
           return (Harness.initial_response bin_writer_unit (Ok ()))))
  ;;

  let%expect_test "updates written before the initial response are queued and flushed \
                   after [Initial_ok], then the eof arrives"
    =
    Harness.with_server_connection
      ~additional_implementations:[ implementation ]
      (fun connection ->
         let%map (_ : Rpc.Pipe_rpc.Id.t) =
           dispatch_iter_exn rpc connection 3 ~f:(print_events ())
         in
         [%expect
           {|
           (update 0)
           (update 1)
           (update 2)
           (closed By_remote_side)
           |}])
  ;;

  let%expect_test "[Initial_error] is a user-level error to the typed client, and the \
                   connection remains usable afterwards"
    =
    Harness.with_server_connection
      ~additional_implementations:[ implementation ]
      (fun connection ->
         let%bind result = Rpc.Pipe_rpc.dispatch rpc connection (-1) >>| ok_exn in
         Expect_test_helpers_core.require_error
           ~print_error:true
           (fun (_ : int Pipe.Reader.t * Rpc.Pipe_rpc.Metadata.t) ->
             [%sexp "unexpectedly succeeded"])
           result;
         [%expect {| negative |}];
         (* An [Initial_error] retires the stream without an [Eof]; dispatching again
            shows the connection was left in a good state. *)
         let%bind pipe, (_ : Rpc.Pipe_rpc.Metadata.t) =
           Rpc.Pipe_rpc.dispatch_exn rpc connection 1
         in
         let%map () =
           Pipe.iter_without_pushback pipe ~f:(fun i ->
             print_s [%message "update" ~_:(i : int)])
         in
         [%expect {| (update 0) |}])
  ;;
end

module%test Expert_state = struct
  let rpc =
    Rpc.State_rpc.create
      ~name:"expert-state"
      ~version:1
      ~bin_query:bin_int
      ~bin_state:bin_int
      ~bin_update:bin_int
      ~bin_error:Error.bin_t
      ()
  ;;

  let implementation =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~rpc_tag:(Rpc.State_rpc.name rpc)
      ~version:(Rpc.State_rpc.version rpc)
      (fun () ~query_info:_ writer buf ~pos ~len:(_ : int) ->
         let query = Harness.read_bin_prot bin_int.reader buf ~pos in
         List.iter
           [ query + 1; query + 2 ]
           ~f:(fun update -> write_int_update writer update);
         Rpc.Pipe_rpc.Direct_stream_writer.close writer;
         return (Harness.initial_response bin_writer_int (Ok query)))
  ;;

  let%expect_test "an [Initial_ok] whose bytes carry a state starts a state rpc" =
    Harness.with_server_connection
      ~additional_implementations:[ implementation ]
      (fun connection ->
         let%bind state, updates, (_ : Rpc.State_rpc.Metadata.t) =
           Rpc.State_rpc.dispatch rpc connection 10 >>| ok_exn >>| ok_exn
         in
         print_s [%message "state" ~_:(state : int)];
         let%map () =
           Pipe.iter_without_pushback updates ~f:(fun update ->
             print_s [%message "update" ~_:(update : int)])
         in
         [%expect
           {|
           (state 10)
           (update 11)
           (update 12)
           |}])
  ;;
end

module%test Expert_rpc_error_pipe = struct
  let rpc = unit_query_int_response_pipe_rpc "expert-rpc-error-pipe"

  let implementation =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
      ~version:(Rpc.Pipe_rpc.version rpc)
      (fun
          ()
          ~query_info:_
          (_ : Nothing.t Rpc.Pipe_rpc.Direct_stream_writer.t)
          (_ : Bigstring.t)
          ~pos:(_ : int)
          ~len:(_ : int)
        ->
         return
           (Streaming_initial_response.Rpc_error
              (Error.of_string "rejected by implementation")))
  ;;

  let%expect_test "[Rpc_error] is an rpc-level error to the typed client" =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection
        ~additional_implementations:[ implementation ]
        (fun connection ->
           let%map result = Rpc.Pipe_rpc.dispatch rpc connection () in
           Expect_test_helpers_core.require_error
             ~hide_positions:true
             ~print_error:true
             (fun (_ : (int Pipe.Reader.t * Rpc.Pipe_rpc.Metadata.t, Error.t) Result.t) ->
               [%sexp "unexpectedly succeeded"])
             result;
           [%expect
             {|
             ((rpc_error (
                Uncaught_exn (
                  (location "server-side raw streaming_rpc computation")
                  (exn "rejected by implementation"))))
              (connection_description ("Client connected via TCP" (localhost PORT)))
              (rpc_name    expert-rpc-error-pipe)
              (rpc_version 1))
             |}]))
  ;;
end

module%test Expert_held_open_pipe = struct
  let rpc = unit_query_int_response_pipe_rpc "expert-held-open-pipe"

  (* Sends a single update and then holds the stream open until the peer closes it. *)
  let implementation ~writer_ivar =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
      ~version:(Rpc.Pipe_rpc.version rpc)
      (fun () ~query_info:_ writer (_ : Bigstring.t) ~pos:(_ : int) ~len:(_ : int) ->
         Ivar.fill_exn writer_ivar writer;
         don't_wait_for
           (let%map () = Rpc.Pipe_rpc.Direct_stream_writer.started writer in
            write_int_update writer 0);
         return (Harness.initial_response bin_writer_unit (Ok ())))
  ;;

  let%expect_test "a client abort closes the expert implementation's writer" =
    let writer_ivar = Ivar.create () in
    Harness.with_server_connection
      ~additional_implementations:[ implementation ~writer_ivar ]
      (fun connection ->
        let got_first_update = Ivar.create () in
        let closed = Ivar.create () in
        let%bind id =
          dispatch_iter_exn rpc connection () ~f:(function
            | Update (_ : int) ->
              Ivar.fill_if_empty got_first_update ();
              Continue
            | Closed reason ->
              Ivar.fill_exn closed reason;
              Continue)
        in
        let%bind () = Ivar.read got_first_update in
        print_endline "received an update; aborting";
        Rpc.Pipe_rpc.abort rpc connection id;
        let%bind reason = Ivar.read closed in
        print_s [%message "closed" ~_:(reason : [ `By_remote_side | `Error of Error.t ])];
        let%bind writer = Ivar.read writer_ivar in
        let%map () = Rpc.Pipe_rpc.Direct_stream_writer.closed writer in
        print_endline "the writer was closed";
        write_int_update writer 0 ~expected_result:`Closed;
        [%expect
          {|
          received an update; aborting
          (closed By_remote_side)
          the writer was closed
          |}])
  ;;
end

module%test Expert_initial_error_pipe = struct
  let rpc = unit_query_int_response_pipe_rpc "expert-initial-error-pipe"

  let implementation ~writer_ivar =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
      ~version:(Rpc.Pipe_rpc.version rpc)
      (fun () ~query_info:_ writer (_ : Bigstring.t) ~pos:(_ : int) ~len:(_ : int) ->
         Ivar.fill_exn writer_ivar writer;
         return
           (Harness.initial_response
              bin_writer_unit
              (Error (Error.of_string "rejected at start"))))
  ;;

  let%expect_test "[Initial_error] retires the stream on the server: the writer is \
                   closed and late writes are rejected"
    =
    let writer_ivar = Ivar.create () in
    Harness.with_server_connection
      ~additional_implementations:[ implementation ~writer_ivar ]
      (fun connection ->
        let%bind result = Rpc.Pipe_rpc.dispatch rpc connection () >>| ok_exn in
        Expect_test_helpers_core.require_error
          ~print_error:true
          (fun (_ : int Pipe.Reader.t * Rpc.Pipe_rpc.Metadata.t) ->
            [%sexp "unexpectedly succeeded"])
          result;
        [%expect {| "rejected at start" |}];
        let%map writer = Ivar.read writer_ivar in
        Expect_test_helpers_core.require
          (Rpc.Pipe_rpc.Direct_stream_writer.is_closed writer);
        write_int_update writer 0 ~expected_result:`Closed)
  ;;
end

module%test Expert_close_with_error_pipe = struct
  let rpc = unit_query_int_response_pipe_rpc "expert-close-with-error-pipe"

  (* Streams one update and then ends the stream via [close_with_error]. *)
  let implementation =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
      ~version:(Rpc.Pipe_rpc.version rpc)
      (fun () ~query_info:_ writer (_ : Bigstring.t) ~pos:(_ : int) ~len:(_ : int) ->
         don't_wait_for
           (let%map () = Rpc.Pipe_rpc.Direct_stream_writer.started writer in
            write_int_update writer 1;
            Rpc.Pipe_rpc.Direct_stream_writer.close_with_error
              writer
              (Error.of_string "went wrong mid-stream"));
         return (Harness.initial_response bin_writer_unit (Ok ())))
  ;;

  let%expect_test "[close_with_error] ends the stream with an rpc-level error as the \
                   close reason"
    =
    Harness.with_server_connection
      ~additional_implementations:[ implementation ]
      (fun connection ->
         let closed = Ivar.create () in
         let%bind (_ : Rpc.Pipe_rpc.Id.t) =
           dispatch_iter_exn rpc connection () ~f:(print_events ~closed ())
         in
         let%map () = Ivar.read closed in
         [%expect
           {|
           (update 1)
           (closed (
             Error (
               Uncaught_exn (
                 (location "server-side raw streaming_rpc computation")
                 (exn "went wrong mid-stream")))))
           |}])
  ;;
end

(* The implementations below raise on purpose and if we don't absorb the exceptions, the
   test setup's implementations-level [on_exception] raises to the main monitor which will
   fail the whole test. *)
let quiet_on_exception =
  Rpc.On_exception.Call
    (fun (_ : Rpc.On_exception.Exception_type.t) (_ : exn) (_ : Rpc.Description.t) -> ())
;;

module%test Expert_sync_exn_pipe = struct
  let rpc = unit_query_int_response_pipe_rpc "expert-sync-exn-pipe"

  (* Raises synchronously, before returning a deferred. *)
  let implementation =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~on_exception:quiet_on_exception
      ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
      ~version:(Rpc.Pipe_rpc.version rpc)
      (fun
          ()
          ~query_info:_
          (_ : Nothing.t Rpc.Pipe_rpc.Direct_stream_writer.t)
          (_ : Bigstring.t)
          ~pos:(_ : int)
          ~len:(_ : int)
        -> failwith "raised synchronously")
  ;;

  let%expect_test "an exception raised synchronously by the implementation is an \
                   rpc-level error to the client"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection
        ~additional_implementations:[ implementation ]
        (fun connection ->
           let%map result = Rpc.Pipe_rpc.dispatch rpc connection () in
           Expect_test_helpers_core.require_error
             ~print_error:true
             (fun (_ : (int Pipe.Reader.t * Rpc.Pipe_rpc.Metadata.t) Or_error.t) ->
               [%sexp "unexpectedly succeeded"])
             result;
           [%expect
             {|
             ((rpc_error (
                Uncaught_exn (
                  (location "server-side raw streaming_rpc computation")
                  (exn (
                    monitor.ml.Error
                    (Failure "raised synchronously")
                    ("<backtrace elided in test>"))))))
              (connection_description ("Client connected via TCP" (localhost PORT)))
              (rpc_name    expert-sync-exn-pipe)
              (rpc_version 1))
             |}]))
  ;;
end

module%test Expert_pending_exn_pipe = struct
  let rpc = unit_query_int_response_pipe_rpc "expert-pending-exn-pipe"

  (* Raises asynchronously while its initial response is still pending. *)
  let implementation =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~on_exception:quiet_on_exception
      ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
      ~version:(Rpc.Pipe_rpc.version rpc)
      (fun
          ()
          ~query_info:_
          (_ : Nothing.t Rpc.Pipe_rpc.Direct_stream_writer.t)
          (_ : Bigstring.t)
          ~pos:(_ : int)
          ~len:(_ : int)
        ->
         upon (Scheduler.yield ()) (fun () ->
           failwith "raised before the initial response");
         Deferred.never ())
  ;;

  let%expect_test "an exception raised in the background before the initial response is \
                   an rpc-level error to the client"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection
        ~additional_implementations:[ implementation ]
        (fun connection ->
           let%map result = Rpc.Pipe_rpc.dispatch rpc connection () in
           Expect_test_helpers_core.require_error
             ~print_error:true
             (fun (_ : (int Pipe.Reader.t * Rpc.Pipe_rpc.Metadata.t) Or_error.t) ->
               [%sexp "unexpectedly succeeded"])
             result;
           [%expect
             {|
             ((rpc_error (
                Uncaught_exn (
                  (location "server-side raw streaming_rpc computation")
                  (exn (
                    monitor.ml.Error
                    (Failure "raised before the initial response")
                    ("<backtrace elided in test>"))))))
              (connection_description ("Client connected via TCP" (localhost PORT)))
              (rpc_name    expert-pending-exn-pipe)
              (rpc_version 1))
             |}]))
  ;;
end

module%test Expert_midstream_exn_pipe = struct
  let rpc = unit_query_int_response_pipe_rpc "expert-midstream-exn-pipe"

  (* Streams one update and then raises in the background. *)
  let implementation =
    Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
      ~on_exception:quiet_on_exception
      ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
      ~version:(Rpc.Pipe_rpc.version rpc)
      (fun () ~query_info:_ writer (_ : Bigstring.t) ~pos:(_ : int) ~len:(_ : int) ->
         don't_wait_for
           (let%map () = Rpc.Pipe_rpc.Direct_stream_writer.started writer in
            write_int_update writer 1;
            failwith "raised mid-stream");
         return (Harness.initial_response bin_writer_unit (Ok ())))
  ;;

  let%expect_test "a background exception after the stream has started closes the stream \
                   with the error"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection
        ~additional_implementations:[ implementation ]
        (fun connection ->
           let closed = Ivar.create () in
           let%bind (_ : Rpc.Pipe_rpc.Id.t) =
             dispatch_iter_exn rpc connection () ~f:(print_events ~closed ())
           in
           let%map () = Ivar.read closed in
           [%expect
             {|
             (update 1)
             (closed (
               Error (
                 Uncaught_exn (
                   monitor.ml.Error
                   (Failure "raised mid-stream")
                   ("<backtrace elided in test>")))))
             |}]))
  ;;
end
