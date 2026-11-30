(* Tests for proxying streaming rpcs with the [State_rpc.Expert] by-name APIs. The
   implementation under test is [proxy_streaming_rpc] below. Each test starts a server and
   a proxy that forwards every rpc the server implements, and dispatches through the chain

   {v client --> proxy (expert dispatch + expert implement) --> server v}

   Clients and server implementations are typed except where a test needs expert control
   over the raw bytes. The transparency property test also dispatches directly to the
   server, to check that the proxy makes no observable difference. *)

open! Core
open! Async
open! Import
module Rpc_metadata = Async_rpc_kernel.Rpc_metadata
module Streaming_initial_response = Rpc.State_rpc.Expert.Streaming_initial_response
module Harness = Streaming_test_harness
module Fixed_rpcs = Harness.Fixed_rpcs

[@@@alert "-expert_streaming_rpc"]

let proxy_streaming_rpc ~rpc_tag ~version =
  Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
    ~rpc_tag
    ~version
    (fun backing_connection ~query_info:_ writer (buf @ local) ~pos ~len ->
       (* [dispatch_iter_for_tag_and_version] takes in a global [buf] *)
       let buf = Bigstring.unsafe_globalize_shared buf in
       let initial = Ivar.create () in
       let dispatch_result =
         Rpc.State_rpc.Expert.dispatch_iter_for_tag_and_version
           backing_connection
           ~rpc_tag
           ~version
           ~metadata:Rpc_metadata.V2.empty
           buf
           ~pos
           ~len
           ~on_initial:(fun kind buf ~pos ~len ->
             let buf = Bigstring.sub buf ~pos ~len in
             let pos = 0 in
             Ivar.fill_exn
               initial
               (match kind with
                | Initial_ok -> Streaming_initial_response.Initial_ok { buf; pos; len }
                | Initial_error -> Initial_error { buf; pos; len }))
           ~f:(fun buf ~pos ~len ->
             (* We don't need to copy here since by returning [Wait], the library will
                prevent the backing connection from overwriting [buf] until the write has
                flushed. This will also give us end-to-end pushback. *)
             match
               Rpc.Pipe_rpc.Direct_stream_writer.Expert.schedule_write
                 writer
                 ~buf
                 ~pos
                 ~len
             with
             | `Closed -> Continue
             | `Flushed { global = flushed } -> Wait flushed)
           ~closed:(fun reason ->
             match reason with
             | `By_remote_side -> Rpc.Pipe_rpc.Direct_stream_writer.close writer
             | `Error error ->
               (* [close_with_error] before the stream has started would mark the writer
                  closed without recording the error and [start] would then end the stream
                  with a clean eof so we guard it with an [upon] here. This is
                  demonstrated by the "[close_with_error]" tests in
                  test_direct_stream_writer.ml. Note that the error could not be relayed
                  before the initial response either since a dispatcher that receives a
                  pipe-closing error before the initial response treats it as a failed
                  dispatch (this is demonstrated in "an rpc-level error before the initial
                  response fails the dispatch" in test_expert_streaming_dispatch.ml) *)
               upon (Rpc.Pipe_rpc.Direct_stream_writer.started writer) (fun () ->
                 Rpc.Pipe_rpc.Direct_stream_writer.close_with_error writer error))
       in
       don't_wait_for
         (match%bind dispatch_result with
          | Error error ->
            Ivar.fill_if_empty initial (Streaming_initial_response.Rpc_error error);
            return ()
          | Ok (Error ()) ->
            (* User-level initial error: the raw bytes were already relayed via
               [on_initial]. *)
            return ()
          | Ok (Ok id) ->
            (* Propagate the abort upstream *)
            let%map () = Rpc.Pipe_rpc.Direct_stream_writer.closed writer in
            Rpc.State_rpc.Expert.abort_for_tag_and_version
              backing_connection
              ~rpc_tag
              ~version
              id);
       Ivar.read initial)
;;

module Rpc_error_pipe = struct
  let rpc =
    Rpc.Pipe_rpc.create
      ~name:"rpc-error-pipe"
      ~version:1
      ~bin_query:bin_unit
      ~bin_response:bin_int
      ~bin_error:Error.bin_t
      ()
  ;;

  let implementation =
    Rpc.Pipe_rpc.implement
      ~on_exception:(Call (fun _ _ _ -> ()))
      (* Swallow the exception so it doesn't reach the test's monitor. This will still
         surface to the client as [Uncaught_exn]. *)
      rpc
      (fun () () -> failwith "rejected by implementation")
  ;;
end

let server_implementations ~on_held_open_pipe_closed ~additional_implementations =
  Rpc.Implementations.create_exn
    ~implementations:
      (Fixed_rpcs.implementations ~on_held_open_pipe_closed
       @ [ Rpc_error_pipe.implementation ]
       @ additional_implementations)
    ~on_exception:(Raise_to_monitor Monitor.main)
    ~on_unknown_rpc:`Continue
;;

let proxy_implementations ~additional_implementations =
  Rpc.Implementations.create_exn
    ~implementations:
      (List.map
         (Fixed_rpcs.descriptions
          @ [ Rpc.Pipe_rpc.description Rpc_error_pipe.rpc ]
          @ List.map additional_implementations ~f:Rpc.Implementation.description)
         ~f:(fun { Rpc.Description.name = rpc_tag; version } ->
           proxy_streaming_rpc ~rpc_tag ~version))
    ~on_exception:(Raise_to_monitor Monitor.main)
    ~on_unknown_rpc:`Continue
;;

let serve ~implementations ~initial_connection_state =
  Async_rpc.Rpc.Connection.serve
    ~implementations
    ~initial_connection_state
    ~where_to_listen:Tcp.Where_to_listen.of_port_chosen_by_os
    ()
;;

let with_client server ~f =
  let port = Tcp.Server.listening_on server in
  Async_rpc.Rpc.Connection.with_client
    (Tcp.Where_to_connect.of_host_and_port { Host_and_port.host = "localhost"; port })
    f
  >>| Result.ok_exn
;;

(* Runs [f] with two client connections to the same server: [direct] talks to it directly,
   [proxied] goes through the proxy. *)
let with_connections
  ?(on_held_open_pipe_closed = ignore)
  ?(additional_implementations = [])
  f
  =
  let%bind server =
    serve
      ~implementations:
        (server_implementations ~on_held_open_pipe_closed ~additional_implementations)
      ~initial_connection_state:(fun (_ : Socket.Address.Inet.t) (_ : Rpc.Connection.t) ->
        ())
  in
  let%bind result =
    with_client server ~f:(fun backing_connection ->
      let%bind proxy_server =
        serve
          ~implementations:(proxy_implementations ~additional_implementations)
          ~initial_connection_state:
            (fun
              (_ : Socket.Address.Inet.t) (_ : Rpc.Connection.t) -> backing_connection)
      in
      let%bind result =
        with_client proxy_server ~f:(fun proxied ->
          with_client server ~f:(fun direct -> f ~direct ~proxied))
      in
      let%map () = Tcp.Server.close proxy_server in
      result)
  in
  let%map () = Tcp.Server.close server in
  result
;;

let with_proxied_connection ?on_held_open_pipe_closed f =
  with_connections
    ?on_held_open_pipe_closed
    (fun ~direct:(_ : Rpc.Connection.t) ~proxied -> f proxied)
;;

module%test [@name "end-to-end behavior through the proxy"] _ = struct
  open Fixed_rpcs

  let%expect_test "pipe rpcs stream updates and eof end to end" =
    with_proxied_connection (fun proxy_connection ->
      let%map () =
        Rpc.Pipe_rpc.dispatch_iter Counting_pipe.rpc proxy_connection 3 ~f:(function
          | Update i ->
            print_s [%message "update" ~_:(i : int)];
            Continue
          | Closed reason ->
            print_s
              [%message "closed" ~_:(reason : [ `By_remote_side | `Error of Error.t ])];
            Continue)
        >>| ok_exn
        >>| Expect_test_helpers_core.require_ok
      in
      [%expect
        {|
        (update 0)
        (update 1)
        (update 2)
        (closed By_remote_side)
        |}])
  ;;

  let%expect_test "state rpcs work end to end (same wire kind as pipe rpcs)" =
    with_proxied_connection (fun proxy_connection ->
      let%bind state, updates, (_ : Rpc.State_rpc.Metadata.t) =
        Rpc.State_rpc.dispatch Counting_state.rpc proxy_connection 10
        >>| Or_error.join
        >>| ok_exn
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

  let%expect_test "user-level initial errors are relayed byte-for-byte" =
    with_proxied_connection (fun proxy_connection ->
      let%map result =
        Rpc.Pipe_rpc.dispatch Initial_user_error_pipe.rpc proxy_connection () >>| ok_exn
      in
      Expect_test_helpers_core.require_error
        ~print_error:true
        (fun (_ : int Pipe.Reader.t * Rpc.Pipe_rpc.Metadata.t) ->
          [%sexp "unexpectedly succeeded"])
        result;
      [%expect {| "rejected with a user-level error" |}])
  ;;

  let%expect_test "rpc-level errors from the implementation are relayed" =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      with_proxied_connection (fun proxy_connection ->
        let%map result = Rpc.Pipe_rpc.dispatch Rpc_error_pipe.rpc proxy_connection () in
        Expect_test_helpers_core.require_error
          ~hide_positions:true
          ~print_error:true
          (fun (_ : (int Pipe.Reader.t * Rpc.Pipe_rpc.Metadata.t, Error.t) Result.t) ->
            [%sexp "unexpectedly succeeded"])
          result;
        (* The double [Uncaught_exn] nesting is expected since rpc-level errors are
           decoded and re-encoded at each hop so each hop adds one layer *)
        [%expect
          {|
          ((rpc_error (
             Uncaught_exn (
               (location "server-side raw streaming_rpc computation")
               (exn (
                 (rpc_error (
                   Uncaught_exn (
                     (location "server-side pipe_rpc computation")
                     (exn (
                       monitor.ml.Error
                       (Failure "rejected by implementation")
                       ("<backtrace elided in test>"))))))
                 (connection_description ("Client connected via TCP" (localhost PORT)))
                 (rpc_name    rpc-error-pipe)
                 (rpc_version 1))))))
           (connection_description ("Client connected via TCP" (localhost PORT)))
           (rpc_name    rpc-error-pipe)
           (rpc_version 1))
          |}]))
  ;;

  let%expect_test "rpc-level errors before the initial response are relayed" =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      with_proxied_connection (fun proxy_connection ->
        let%map result =
          Rpc.Pipe_rpc.dispatch Unimplemented_pipe.rpc proxy_connection ()
        in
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
               (exn (
                 (rpc_error (Unimplemented_rpc unimplemented-pipe (Version 1)))
                 (connection_description ("Client connected via TCP" (localhost PORT)))
                 (rpc_name    unimplemented-pipe)
                 (rpc_version 1))))))
           (connection_description ("Client connected via TCP" (localhost PORT)))
           (rpc_name    unimplemented-pipe)
           (rpc_version 1))
          |}]))
  ;;

  let%expect_test "malformed initial responses fail the expert dispatch with a bin-io \
                   error"
    =
    Expect_test_helpers_async.with_temporarily_async Backtrace.elide true ~f:(fun () ->
      with_proxied_connection (fun proxy_connection ->
        let%map result =
          Rpc.Pipe_rpc.dispatch Garbage_initial_pipe.rpc proxy_connection ()
        in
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
               (exn (
                 (rpc_error (
                   Bin_io_exn (
                     (location
                      "client-side raw streaming_rpc initial_response un-bin-io'ing")
                     (exn (common.ml.Read_error "Sum_tag / result.ml.Stable.V1.t" 16)))))
                 (connection_description ("Client connected via TCP" (localhost PORT)))
                 (rpc_name    garbage-initial-pipe)
                 (rpc_version 1))))))
           (connection_description ("Client connected via TCP" (localhost PORT)))
           (rpc_name    garbage-initial-pipe)
           (rpc_version 1))
          |}]))
  ;;

  let%expect_test "mid-stream rpc-level errors are relayed via [close_with_error]" =
    with_proxied_connection (fun proxy_connection ->
      let closed = Ivar.create () in
      let%bind (_ : Rpc.Pipe_rpc.Id.t) =
        Rpc.Pipe_rpc.dispatch_iter
          Close_with_error_pipe.rpc
          proxy_connection
          ()
          ~f:(function
          | Update i ->
            print_s [%message "update" ~_:(i : int)];
            Continue
          | Closed reason ->
            Ivar.fill_exn closed reason;
            Continue)
        >>| Or_error.join
        >>| ok_exn
      in
      let%map reason = Ivar.read closed in
      (match reason with
       | `By_remote_side -> print_endline "closed by remote side"
       | `Error error ->
         Expect_test_helpers_core.print_s
           ~hide_positions:true
           ~hide_paths:true
           [%message "closed with error" ~_:(error : Error.t)]);
      [%expect
        {|
        (update 1)
        (update 2)
        ("closed with error" (
          Uncaught_exn (
            (location "server-side raw streaming_rpc computation")
            (exn (
              Uncaught_exn (
                (location "server-side pipe_rpc computation")
                (exn      "went wrong mid-stream")))))))
        |}])
  ;;

  let%expect_test "aborts are acked to the client and propagated to the server" =
    let server_observed_close = Ivar.create () in
    with_proxied_connection
      ~on_held_open_pipe_closed:(fun () -> Ivar.fill_if_empty server_observed_close ())
      (fun proxy_connection ->
        let got_first_update = Ivar.create () in
        let closed = Ivar.create () in
        let%bind id =
          Rpc.Pipe_rpc.dispatch_iter Held_open_pipe.rpc proxy_connection () ~f:(function
            | Update (_ : int) ->
              Ivar.fill_if_empty got_first_update ();
              Continue
            | Closed reason ->
              Ivar.fill_exn closed reason;
              Continue)
          >>| Or_error.join
          >>| ok_exn
        in
        let%bind () = Ivar.read got_first_update in
        print_endline "received an update; aborting";
        Rpc.Pipe_rpc.abort Held_open_pipe.rpc proxy_connection id;
        let%bind reason = Ivar.read closed in
        print_s [%message "closed" ~_:(reason : [ `By_remote_side | `Error of Error.t ])];
        let%map () = Ivar.read server_observed_close in
        print_endline "server observed the stream closing";
        [%expect
          {|
          received an update; aborting
          (closed By_remote_side)
          server observed the stream closing
          |}])
  ;;
end

module%test [@name "the proxy and the expert APIs are transparent"] _ = struct
  (* A server-side script for a single streaming rpc, sent as the query. Used by the
     property test below to check that the proxy is transparent: streams every element of
     [updates] and then terminates as described by [termination]. *)
  module Scenario = struct
    module Termination = struct
      type t =
        | Eof
        | User_initial_error of string
        | Close_with_error of string
      [@@deriving bin_io, compare, sexp]

      let quickcheck_generator =
        Quickcheck.Generator.union
          [ Quickcheck.Generator.return Eof
          ; Quickcheck.Generator.map
              (String.gen_nonempty' Char.gen_alphanum)
              ~f:(fun message -> User_initial_error message)
          ; Quickcheck.Generator.map
              (String.gen_nonempty' Char.gen_alphanum)
              ~f:(fun message -> Close_with_error message)
          ]
      ;;
    end

    type t =
      { updates : string list
      ; termination : Termination.t
      }
    [@@deriving bin_io, compare, sexp]

    let quickcheck_generator =
      let open Quickcheck.Generator.Let_syntax in
      let update =
        let%bind len =
          Quickcheck.Generator.weighted_union
            [ 1., return 0
            ; 4., Int.gen_incl 1 32
            ; 2., Int.gen_incl 1_000 2_000
            ; 1., Int.gen_incl 60_000 70_000
            ]
        in
        String.gen_with_length len Char.quickcheck_generator
      in
      let%bind num_updates = Int.gen_incl 0 10 in
      let%bind updates = List.gen_with_length num_updates update in
      let%map termination = Termination.quickcheck_generator in
      { updates; termination }
    ;;
  end

  let scenario_rpc ~name =
    Rpc.Pipe_rpc.create
      ~name
      ~version:1
      ~bin_query:Scenario.bin_t
      ~bin_response:bin_string
      ~bin_error:Error.bin_t
      ()
  ;;

  (* The same scenario rpc implemented with the typed [implement_direct] and with the
     expert [implement_direct_for_tag_and_version], under different names so both can live
     in the same server. *)
  let typed_scenario_rpc = scenario_rpc ~name:"scenario-pipe-typed"
  let expert_scenario_rpc = scenario_rpc ~name:"scenario-pipe-expert"

  let implementations =
    [ Rpc.Pipe_rpc.implement_direct
        typed_scenario_rpc
        (fun () (scenario : Scenario.t) writer ->
           match scenario.termination with
           | User_initial_error message -> return (Error (Error.of_string message))
           | Eof ->
             List.iter scenario.updates ~f:(fun update ->
               Rpc.Pipe_rpc.Direct_stream_writer.write_without_pushback writer update
               |> (ignore : [ `Ok | `Closed ] -> unit));
             Rpc.Pipe_rpc.Direct_stream_writer.close writer;
             return (Ok ())
           | Close_with_error message ->
             List.iter scenario.updates ~f:(fun update ->
               Rpc.Pipe_rpc.Direct_stream_writer.write_without_pushback writer update
               |> (ignore : [ `Ok | `Closed ] -> unit));
             (* [close_with_error] before the stream has started would be swallowed (see
                its documentation), so wait for the stream to start. *)
             upon (Rpc.Pipe_rpc.Direct_stream_writer.started writer) (fun () ->
               Rpc.Pipe_rpc.Direct_stream_writer.close_with_error
                 writer
                 (Error.of_string message));
             return (Ok ()))
    ; Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
        ~rpc_tag:(Rpc.Pipe_rpc.name expert_scenario_rpc)
        ~version:(Rpc.Pipe_rpc.version expert_scenario_rpc)
        (fun () ~query_info:_ writer buf ~pos ~len:(_ : int) ->
           let scenario = Harness.read_bin_prot Scenario.bin_t.reader buf ~pos in
           match scenario.termination with
           | User_initial_error message ->
             return
               (Harness.initial_response
                  bin_writer_unit
                  (Error (Error.of_string message)))
           | Eof ->
             List.iter scenario.updates ~f:(fun update ->
               Harness.write_update bin_writer_string writer update);
             Rpc.Pipe_rpc.Direct_stream_writer.close writer;
             return (Harness.initial_response bin_writer_unit (Ok ()))
           | Close_with_error message ->
             List.iter scenario.updates ~f:(fun update ->
               Harness.write_update bin_writer_string writer update);
             (* As in the typed implementation, [close_with_error] must wait for the
                stream to start. *)
             upon (Rpc.Pipe_rpc.Direct_stream_writer.started writer) (fun () ->
               Rpc.Pipe_rpc.Direct_stream_writer.close_with_error
                 writer
                 (Error.of_string message));
             return (Harness.initial_response bin_writer_unit (Ok ())))
    ]
  ;;

  (* Everything a typed client observes when dispatching a scenario rpc. Mid-stream errors
     are recorded as [Closed_with_error] without the message since each proxy hop
     legitimately adds a layer of [Uncaught_exn] wrapping; [run_scenario] separately
     checks that the original message survives the wrapping. *)
  module Trace = struct
    module Event = struct
      type t =
        | Update of string
        | Closed_by_remote_side
        | Closed_with_error
      [@@deriving compare, sexp_of]
    end

    type t =
      { initial : (unit, string) Result.t
      ; events : Event.t list
      }
    [@@deriving compare, sexp_of]
  end

  let expected_trace ({ updates; termination } : Scenario.t) : Trace.t =
    let update_events = List.map updates ~f:(fun update -> Trace.Event.Update update) in
    match termination with
    | User_initial_error message -> { initial = Error message; events = [] }
    | Eof -> { initial = Ok (); events = update_events @ [ Closed_by_remote_side ] }
    | Close_with_error (_ : string) ->
      { initial = Ok (); events = update_events @ [ Closed_with_error ] }
  ;;

  let record_closed (scenario : Scenario.t) ~events ~closed reason =
    (match reason with
     | `By_remote_side -> events := Trace.Event.Closed_by_remote_side :: !events
     | `Error error ->
       (match scenario.termination with
        | Close_with_error message
          when String.is_substring (Error.to_string_hum error) ~substring:message -> ()
        | Eof | User_initial_error _ | Close_with_error _ ->
          raise_s
            [%message "unexpected close error" (scenario : Scenario.t) (error : Error.t)]);
       events := Trace.Event.Closed_with_error :: !events);
    Ivar.fill_exn closed ()
  ;;

  let run_scenario connection rpc (scenario : Scenario.t) : Trace.t Deferred.t =
    let events = ref [] in
    let closed = Ivar.create () in
    match%bind
      Rpc.Pipe_rpc.dispatch_iter rpc connection scenario ~f:(function
        | Update update ->
          events := Trace.Event.Update update :: !events;
          Continue
        | Closed reason ->
          record_closed scenario ~events ~closed reason;
          Continue)
      >>| ok_exn
    with
    | Error user_error ->
      return { Trace.initial = Error (Error.to_string_hum user_error); events = [] }
    | Ok (_ : Rpc.Pipe_rpc.Id.t) ->
      let%map () = Ivar.read closed in
      { Trace.initial = Ok (); events = List.rev !events }
  ;;

  let run_scenario_expert connection rpc (scenario : Scenario.t) : Trace.t Deferred.t =
    let initial = ref None in
    let events = ref [] in
    let closed = Ivar.create () in
    let query = Bin_prot.Utils.bin_dump Scenario.bin_writer_t scenario in
    match%bind
      Rpc.State_rpc.Expert.dispatch_iter_for_tag_and_version
        connection
        ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
        ~version:(Rpc.Pipe_rpc.version rpc)
        ~metadata:Rpc_metadata.V2.empty
        query
        ~pos:0
        ~len:(Bigstring.length query)
        ~on_initial:
          (fun
            (_ : Streaming_initial_response.Kind.t) buf ~pos ~len:(_ : int) ->
          let message =
            Harness.read_bin_prot
              (Protocol.Stream_initial_message.bin_reader_t
                 bin_unit.reader
                 Error.bin_t.reader)
              buf
              ~pos
          in
          initial := Some (Result.map_error message.initial ~f:Error.to_string_hum))
        ~f:(fun buf ~pos ~len:(_ : int) ->
          let update = Harness.read_bin_prot bin_string.reader buf ~pos in
          events := Trace.Event.Update update :: !events;
          Continue)
        ~closed:(record_closed scenario ~events ~closed)
      >>| ok_exn
    with
    | Error () ->
      (* User-level initial error: the raw bytes were relayed via [on_initial]. *)
      (match Option.value_exn !initial with
       | Ok () ->
         raise_s [%message "expected a user-level initial error" (scenario : Scenario.t)]
       | Error message -> return { Trace.initial = Error message; events = [] })
    | Ok (_ : Rpc.State_rpc.Id.t) ->
      let%map () = Ivar.read closed in
      { Trace.initial = Ok (); events = List.rev !events }
  ;;

  let%expect_test "property test" =
    with_connections ~additional_implementations:implementations (fun ~direct ~proxied ->
      Quickcheck.async_test
        ~trials:2000
        ~sexp_of:[%sexp_of: Scenario.t]
        Scenario.quickcheck_generator
        ~f:(fun scenario ->
          let expect = expected_trace scenario in
          Deferred.List.iter
            ~how:`Parallel
            [ "direct-typed", run_scenario direct typed_scenario_rpc
            ; "direct-expert", run_scenario direct expert_scenario_rpc
            ; "proxied-typed", run_scenario proxied typed_scenario_rpc
            ; "proxied-expert", run_scenario proxied expert_scenario_rpc
            ; "expert-dispatch-typed", run_scenario_expert direct typed_scenario_rpc
            ; "expert-dispatch-expert", run_scenario_expert direct expert_scenario_rpc
            ]
            ~f:(fun (leg, run) ->
              let%map trace = run scenario in
              [%test_result: Trace.t] trace ~expect ~message:leg)))
  ;;
end
