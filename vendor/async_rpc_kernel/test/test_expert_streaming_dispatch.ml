(* Tests for [State_rpc.Expert.dispatch_iter_for_tag_and_version] *)

open! Core
open! Async
open! Import
module Harness = Streaming_test_harness
module Fixed_rpcs = Harness.Fixed_rpcs
module Rpc_metadata = Async_rpc_kernel.Rpc_metadata

[@@@alert "-expert_streaming_rpc"]

let decode_initial bin_reader_state buf ~pos =
  (Harness.read_bin_prot
     (Protocol.Stream_initial_message.bin_reader_t bin_reader_state Error.bin_t.reader)
     buf
     ~pos)
    .initial
;;

let dispatch_and_print
  (type state)
  connection
  ~rpc_tag
  ~version
  ~bin_writer_query
  ~query
  ~bin_reader_state
  ~sexp_of_state
  =
  let query = Bin_prot.Utils.bin_dump bin_writer_query query in
  let closed = Ivar.create () in
  let%bind result =
    Rpc.State_rpc.Expert.dispatch_iter_for_tag_and_version
      connection
      ~rpc_tag
      ~version
      ~metadata:Rpc_metadata.V2.empty
      query
      ~pos:0
      ~len:(Bigstring.length query)
      ~on_initial:(fun kind buf ~pos ~len:(_ : int) ->
        let initial : state Or_error.t = decode_initial bin_reader_state buf ~pos in
        print_s
          [%message
            "initial"
              ~_:(kind : Rpc.State_rpc.Expert.Streaming_initial_response.Kind.t)
              ~_:
                (Result.map_error initial ~f:Error.to_string_hum
                 : (state, string) Result.t)])
      ~f:(fun buf ~pos ~len:(_ : int) ->
        let update = Harness.read_bin_prot bin_int.reader buf ~pos in
        print_s [%message "update" ~_:(update : int)];
        Continue)
      ~closed:(fun reason ->
        (match reason with
         | `By_remote_side -> print_s [%message "closed" "By_remote_side"]
         | `Error error ->
           Expect_test_helpers_core.print_s
             ~hide_positions:true
             ~hide_paths:true
             [%message "closed with error" ~_:(error : Error.t)]);
        Ivar.fill_exn closed ())
  in
  match result with
  | Error error ->
    Expect_test_helpers_core.print_s
      ~hide_positions:true
      ~hide_paths:true
      [%message "dispatch failed" ~_:(error : Error.t)];
    return ()
  | Ok (Error ()) ->
    (* The stream never started so [closed] will not be called. *)
    print_endline "dispatch returned a user-level error";
    return ()
  | Ok (Ok (_ : Rpc.State_rpc.Id.t)) ->
    print_endline "dispatch returned a stream id";
    Ivar.read closed
;;

let%expect_test "a typed pipe server: initial ok, then updates, then eof" =
  Harness.with_server_connection (fun connection ->
    let%map () =
      dispatch_and_print
        connection
        ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Counting_pipe.rpc)
        ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Counting_pipe.rpc)
        ~bin_writer_query:bin_writer_int
        ~query:3
        ~bin_reader_state:bin_unit.reader
        ~sexp_of_state:[%sexp_of: unit]
    in
    [%expect
      {|
      (initial Initial_ok (Ok ()))
      (update 0)
      (update 1)
      (update 2)
      (closed By_remote_side)
      dispatch returned a stream id
      |}])
;;

let%expect_test "a typed state server: the initial ok bytes carry the state" =
  Harness.with_server_connection (fun connection ->
    let%map () =
      dispatch_and_print
        connection
        ~rpc_tag:(Rpc.State_rpc.name Fixed_rpcs.Counting_state.rpc)
        ~version:(Rpc.State_rpc.version Fixed_rpcs.Counting_state.rpc)
        ~bin_writer_query:bin_writer_int
        ~query:10
        ~bin_reader_state:bin_int.reader
        ~sexp_of_state:[%sexp_of: int]
    in
    [%expect
      {|
      (initial Initial_ok (Ok 10))
      (update 11)
      (update 12)
      (closed By_remote_side)
      dispatch returned a stream id
      |}])
;;

let%expect_test "a user-level initial error: classified [Initial_error], and neither [f] \
                 nor [closed] is called"
  =
  Harness.with_server_connection (fun connection ->
    let%map () =
      dispatch_and_print
        connection
        ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Initial_user_error_pipe.rpc)
        ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Initial_user_error_pipe.rpc)
        ~bin_writer_query:bin_writer_unit
        ~query:()
        ~bin_reader_state:bin_unit.reader
        ~sexp_of_state:[%sexp_of: unit]
    in
    [%expect
      {|
      (initial Initial_error (Error "rejected with a user-level error"))
      dispatch returned a user-level error
      |}])
;;

let%expect_test "an rpc-level error before the initial response fails the dispatch, and \
                 [on_initial] is never called"
  =
  Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
    Harness.with_server_connection (fun connection ->
      let%map () =
        dispatch_and_print
          connection
          ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Unimplemented_pipe.rpc)
          ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Unimplemented_pipe.rpc)
          ~bin_writer_query:bin_writer_unit
          ~query:()
          ~bin_reader_state:bin_unit.reader
          ~sexp_of_state:[%sexp_of: unit]
      in
      [%expect
        {|
        ("dispatch failed" (
          (rpc_error (Unimplemented_rpc unimplemented-pipe (Version 1)))
          (connection_description ("Client connected via TCP" (localhost PORT)))
          (rpc_name    unimplemented-pipe)
          (rpc_version 1)))
        |}]))
;;

let%expect_test "a malformed initial response fails the dispatch with a bin-io error" =
  Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
    Harness.with_server_connection (fun connection ->
      let%map () =
        dispatch_and_print
          connection
          ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Garbage_initial_pipe.rpc)
          ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Garbage_initial_pipe.rpc)
          ~bin_writer_query:bin_writer_unit
          ~query:()
          ~bin_reader_state:bin_unit.reader
          ~sexp_of_state:[%sexp_of: unit]
      in
      [%expect
        {|
        ("dispatch failed" (
          (rpc_error (
            Bin_io_exn (
              (location
               "client-side raw streaming_rpc initial_response un-bin-io'ing")
              (exn (common.ml.Read_error "Sum_tag / result.ml.Stable.V1.t" 16)))))
          (connection_description ("Client connected via TCP" (localhost PORT)))
          (rpc_name    garbage-initial-pipe)
          (rpc_version 1)))
        |}]))
;;

let%expect_test "a mid-stream [close_with_error] closes the stream with an error" =
  Harness.with_server_connection (fun connection ->
    let%map () =
      dispatch_and_print
        connection
        ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Close_with_error_pipe.rpc)
        ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Close_with_error_pipe.rpc)
        ~bin_writer_query:bin_writer_unit
        ~query:()
        ~bin_reader_state:bin_unit.reader
        ~sexp_of_state:[%sexp_of: unit]
    in
    [%expect
      {|
      (initial Initial_ok (Ok ()))
      (update 1)
      (update 2)
      ("closed with error" (
        Uncaught_exn (
          (location "server-side pipe_rpc computation")
          (exn      "went wrong mid-stream"))))
      dispatch returned a stream id
      |}])
;;

let%expect_test "[abort_for_tag_and_version] is acked by the server and observed by it, \
                 and aborting an already-ended stream is harmless"
  =
  let server_observed_close = Ivar.create () in
  Harness.with_server_connection
    ~on_held_open_pipe_closed:(fun () -> Ivar.fill_if_empty server_observed_close ())
    (fun connection ->
      let rpc_tag = Rpc.Pipe_rpc.name Fixed_rpcs.Held_open_pipe.rpc in
      let version = Rpc.Pipe_rpc.version Fixed_rpcs.Held_open_pipe.rpc in
      let got_first_update = Ivar.create () in
      let closed = Ivar.create () in
      let query = Bin_prot.Utils.bin_dump bin_writer_unit () in
      let%bind id =
        Rpc.State_rpc.Expert.dispatch_iter_for_tag_and_version
          connection
          ~rpc_tag
          ~version
          ~metadata:Rpc_metadata.V2.empty
          query
          ~pos:0
          ~len:(Bigstring.length query)
          ~on_initial:
            (fun
              (_ : Rpc.State_rpc.Expert.Streaming_initial_response.Kind.t)
              (_ : Bigstring.t)
              ~pos:(_ : int)
              ~len:(_ : int)
            -> ())
          ~f:(fun (_ : Bigstring.t) ~pos:(_ : int) ~len:(_ : int) ->
            Ivar.fill_if_empty got_first_update ();
            Continue)
          ~closed:(fun reason -> Ivar.fill_exn closed reason)
        >>| ok_exn
        >>| Result.map_error ~f:(fun () -> Error.of_string "unexpected initial error")
        >>| Or_error.ok_exn
      in
      let%bind () = Ivar.read got_first_update in
      print_endline "received an update; aborting";
      Rpc.State_rpc.Expert.abort_for_tag_and_version connection ~rpc_tag ~version id;
      let%bind reason = Ivar.read closed in
      print_s [%message "closed" ~_:(reason : [ `By_remote_side | `Error of Error.t ])];
      let%map () = Ivar.read server_observed_close in
      print_endline "server observed the stream closing";
      Rpc.State_rpc.Expert.abort_for_tag_and_version connection ~rpc_tag ~version id;
      [%expect
        {|
        received an update; aborting
        (closed By_remote_side)
        server observed the stream closing
        |}])
;;

(* These tests document the current behavior when the caller's callbacks raise:

   - A raise in [f] is caught: [closed] is told about it via [`Error (Uncaught_exn ...)]
     and the stream's response handler is removed, but no abort is sent to the server. The
     connection survives unless the server sends another message for the removed stream,
     in which case the client sees [Unknown_query_id] and closes the whole connection.

   - Raises in [on_initial] and [closed] are not caught: they escape into the connection's
     message-processing loop and close the whole connection. When [closed] raises, the
     connection teardown notifies the still-registered stream of the error, so [closed] is
     called a second time.

   Note that these behaviors are consistent with [Pipe_rpc.Expert.dispatch_iter] and
   [State_rpc.dispatch_fold].
*)
module%test [@name "raising callbacks"] _ = struct
  let print_close_reason connection =
    let%map reason = Rpc.Connection.close_reason connection ~on_close:`started in
    Expect_test_helpers_core.print_s
      ~hide_positions:true
      ~hide_paths:true
      [%message "connection closed" ~reason:(reason : Info.Portable.t)]
  ;;

  module Raise_in = struct
    type t =
      | On_initial
      | F
      (* [closed] only raises the first time it is called so that a second invocation is
         visible in the output. *)
      | First_closed_call
  end

  (* Dispatches and prints every callback invocation, raising in the requested callback.
     Returns a deferred that is determined once [closed] has been called at least once. *)
  let dispatch_raising
    connection
    ~rpc_tag
    ~version
    ~bin_writer_query
    ~query
    ~(raise_in : Raise_in.t)
    =
    let query = Bin_prot.Utils.bin_dump bin_writer_query query in
    let closed_calls = ref 0 in
    let closed_called = Ivar.create () in
    let%map result =
      Rpc.State_rpc.Expert.dispatch_iter_for_tag_and_version
        connection
        ~rpc_tag
        ~version
        ~metadata:Rpc_metadata.V2.empty
        query
        ~pos:0
        ~len:(Bigstring.length query)
        ~on_initial:(fun kind (_ : Bigstring.t) ~pos:(_ : int) ~len:(_ : int) ->
          print_s
            [%message
              "on_initial"
                ~_:(kind : Rpc.State_rpc.Expert.Streaming_initial_response.Kind.t)];
          match raise_in with
          | On_initial -> failwith "raised in [on_initial]"
          | F | First_closed_call -> ())
        ~f:(fun buf ~pos ~len:(_ : int) ->
          let update = Harness.read_bin_prot bin_int.reader buf ~pos in
          print_s [%message "update" ~_:(update : int)];
          (match raise_in with
           | F -> failwith "raised in [f]"
           | On_initial | First_closed_call -> ());
          Continue)
        ~closed:(fun reason ->
          incr closed_calls;
          Expect_test_helpers_core.print_s
            ~hide_positions:true
            ~hide_paths:true
            [%message
              "closed"
                ~call:(!closed_calls : int)
                ~_:(reason : [ `By_remote_side | `Error of Error.t ])];
          Ivar.fill_if_empty closed_called ();
          match raise_in with
          | First_closed_call when !closed_calls = 1 -> failwith "raised in [closed]"
          | On_initial | F | First_closed_call -> ())
    in
    (match result with
     | Error error ->
       Expect_test_helpers_core.print_s
         ~hide_positions:true
         ~hide_paths:true
         [%message "dispatch failed" ~_:(error : Error.t)]
     | Ok (Error ()) -> print_endline "dispatch returned a user-level error"
     | Ok (Ok (_ : Rpc.State_rpc.Id.t)) -> print_endline "dispatch returned a stream id");
    `Close_called_deferred (Ivar.read closed_called)
  ;;

  module One_update_then_silent_pipe = struct
    let rpc =
      Rpc.Pipe_rpc.create
        ~name:"one-update-then-silent-pipe"
        ~version:1
        ~bin_query:bin_unit
        ~bin_response:bin_int
        ~bin_error:Error.bin_t
        ()
    ;;

    (* Writes a single update and then goes silent, keeping the stream open. *)
    let implementation ~writer_ivar =
      Rpc.Pipe_rpc.implement_direct rpc (fun () () writer ->
        Ivar.fill_exn writer_ivar writer;
        don't_wait_for
          (let%map () = Rpc.Pipe_rpc.Direct_stream_writer.started writer in
           Rpc.Pipe_rpc.Direct_stream_writer.write_without_pushback writer 0
           |> (ignore : [ `Ok | `Closed ] -> unit));
        return (Ok ()))
    ;;
  end

  let%expect_test "[f] raising closes the stream with [Uncaught_exn] but no abort is \
                   sent to the server, and the connection survives"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      let writer_ivar = Ivar.create () in
      Harness.with_server_connection
        ~additional_implementations:
          [ One_update_then_silent_pipe.implementation ~writer_ivar ]
        (fun connection ->
          let%bind (`Close_called_deferred closed_called) =
            dispatch_raising
              connection
              ~rpc_tag:(Rpc.Pipe_rpc.name One_update_then_silent_pipe.rpc)
              ~version:(Rpc.Pipe_rpc.version One_update_then_silent_pipe.rpc)
              ~bin_writer_query:bin_writer_unit
              ~query:()
              ~raise_in:F
          in
          let%bind () = closed_called in
          (* A successful roundtrip on the same connection shows that the connection
             survived, and guarantees the server would have seen an abort by now if one
             had been sent. *)
          let%map (_ : int Pipe.Reader.t), (_ : Rpc.Pipe_rpc.Metadata.t) =
            Rpc.Pipe_rpc.dispatch Fixed_rpcs.Counting_pipe.rpc connection 0
            >>| ok_exn
            >>| ok_exn
          in
          print_endline "second dispatch on the same connection succeeded";
          let writer = Ivar.value_exn writer_ivar in
          (match Deferred.peek (Rpc.Pipe_rpc.Direct_stream_writer.closed writer) with
           | None ->
             print_endline "server-side stream writer is still open: no abort was sent"
           | Some () -> print_endline "server-side stream writer was closed");
          [%expect
            {|
            (on_initial Initial_ok)
            (update 0)
            (closed
              (call 1)
              (Error (
                Uncaught_exn (
                  "Uncaught exception in expert update handler"
                  (exn (Failure "raised in [f]"))))))
            dispatch returned a stream id
            second dispatch on the same connection succeeded
            server-side stream writer is still open: no abort was sent
            |}]))
  ;;

  let%expect_test "[f] raising while the server has more updates in flight: the response \
                   handler was removed without an abort, so the next update closes the \
                   whole connection with [Unknown_query_id]"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection (fun connection ->
        let%bind (`Close_called_deferred closed_called) =
          dispatch_raising
            connection
            ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Counting_pipe.rpc)
            ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Counting_pipe.rpc)
            ~bin_writer_query:bin_writer_int
            ~query:3
            ~raise_in:F
        in
        let%bind () = closed_called in
        let%map () = print_close_reason connection in
        [%expect
          {|
          (on_initial Initial_ok)
          (update 0)
          (closed
            (call 1)
            (Error (
              Uncaught_exn (
                "Uncaught exception in expert update handler"
                (exn (Failure "raised in [f]"))))))
          dispatch returned a stream id
          ("connection closed" (
            reason (
              "Rpc message handling loop stopped"
              (Unknown_query_id 10)
              (connection_description ("Client connected via TCP" (localhost PORT))))))
          |}]))
  ;;

  let%expect_test "[on_initial] raising on [Initial_ok] closes the whole connection; the \
                   dispatch fails and neither [f] nor [closed] is ever called"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection (fun connection ->
        let%bind (_ : [ `Close_called_deferred of unit Deferred.t ]) =
          dispatch_raising
            connection
            ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Counting_pipe.rpc)
            ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Counting_pipe.rpc)
            ~bin_writer_query:bin_writer_int
            ~query:1
            ~raise_in:On_initial
        in
        let%map () = print_close_reason connection in
        [%expect
          {|
          (on_initial Initial_ok)
          ("dispatch failed" (
            (rpc_error (
              Uncaught_exn (
                monitor.ml.Error
                (Failure "raised in [on_initial]")
                ("<backtrace elided in test>" "Caught by monitor RPC connection loop"))))
            (connection_description ("Client connected via TCP" (localhost PORT)))
            (rpc_name    counting-pipe)
            (rpc_version 1)))
          ("connection closed" (
            reason (
              ("exn raised in RPC connection loop" (
                monitor.ml.Error
                (Failure "raised in [on_initial]")
                ("<backtrace elided in test>" "Caught by monitor RPC connection loop")))
              (connection_description ("Client connected via TCP" (localhost PORT))))))
          |}]))
  ;;

  let%expect_test "[on_initial] raising on [Initial_error]: same as the [Initial_ok] \
                   case since [on_initial] runs before the dispatch result is determined"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection (fun connection ->
        let%bind (_ : [ `Close_called_deferred of unit Deferred.t ]) =
          dispatch_raising
            connection
            ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Initial_user_error_pipe.rpc)
            ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Initial_user_error_pipe.rpc)
            ~bin_writer_query:bin_writer_unit
            ~query:()
            ~raise_in:On_initial
        in
        let%map () = print_close_reason connection in
        [%expect
          {|
          (on_initial Initial_error)
          ("dispatch failed" (
            (rpc_error (
              Uncaught_exn (
                monitor.ml.Error
                (Failure "raised in [on_initial]")
                ("<backtrace elided in test>" "Caught by monitor RPC connection loop"))))
            (connection_description ("Client connected via TCP" (localhost PORT)))
            (rpc_name    initial-user-error-pipe)
            (rpc_version 1)))
          ("connection closed" (
            reason (
              ("exn raised in RPC connection loop" (
                monitor.ml.Error
                (Failure "raised in [on_initial]")
                ("<backtrace elided in test>" "Caught by monitor RPC connection loop")))
              (connection_description ("Client connected via TCP" (localhost PORT))))))
          |}]))
  ;;

  let%expect_test "[closed] raising on [`By_remote_side]: the whole connection closes \
                   and the teardown calls [closed] a second time with the error"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection (fun connection ->
        let%bind (`Close_called_deferred closed_called) =
          dispatch_raising
            connection
            ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Counting_pipe.rpc)
            ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Counting_pipe.rpc)
            ~bin_writer_query:bin_writer_int
            ~query:0
            ~raise_in:First_closed_call
        in
        let%bind () = closed_called in
        let%map () = print_close_reason connection in
        [%expect
          {|
          (on_initial Initial_ok)
          (closed (call 1) By_remote_side)
          dispatch returned a stream id
          (closed
            (call 2)
            (Error (
              Uncaught_exn (
                monitor.ml.Error
                (Failure "raised in [closed]")
                ("<backtrace elided in test>" "Caught by monitor RPC connection loop")))))
          ("connection closed" (
            reason (
              ("exn raised in RPC connection loop" (
                monitor.ml.Error
                (Failure "raised in [closed]")
                ("<backtrace elided in test>" "Caught by monitor RPC connection loop")))
              (connection_description ("Client connected via TCP" (localhost PORT))))))
          |}]))
  ;;

  let%expect_test "[closed] raising on a mid-stream error: the whole connection closes \
                   and the teardown calls [closed] a second time with the error"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      Harness.with_server_connection (fun connection ->
        let%bind (`Close_called_deferred closed_called) =
          dispatch_raising
            connection
            ~rpc_tag:(Rpc.Pipe_rpc.name Fixed_rpcs.Close_with_error_pipe.rpc)
            ~version:(Rpc.Pipe_rpc.version Fixed_rpcs.Close_with_error_pipe.rpc)
            ~bin_writer_query:bin_writer_unit
            ~query:()
            ~raise_in:First_closed_call
        in
        let%bind () = closed_called in
        let%map () = print_close_reason connection in
        [%expect
          {|
          (on_initial Initial_ok)
          (update 1)
          (update 2)
          (closed
            (call 1)
            (Error (
              Uncaught_exn (
                (location "server-side pipe_rpc computation")
                (exn      "went wrong mid-stream")))))
          dispatch returned a stream id
          (closed
            (call 2)
            (Error (
              Uncaught_exn (
                monitor.ml.Error
                (Failure "raised in [closed]")
                ("<backtrace elided in test>" "Caught by monitor RPC connection loop")))))
          ("connection closed" (
            reason (
              ("exn raised in RPC connection loop" (
                monitor.ml.Error
                (Failure "raised in [closed]")
                ("<backtrace elided in test>" "Caught by monitor RPC connection loop")))
              (connection_description ("Client connected via TCP" (localhost PORT))))))
          |}]))
  ;;
end
