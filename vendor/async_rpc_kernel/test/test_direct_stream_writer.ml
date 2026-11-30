open! Core
open! Async

let read_and_expect pipe ~expect =
  let%map value = Pipe.read_exn pipe in
  [%test_result: int] ~expect value
;;

let rpc =
  Rpc.Pipe_rpc.create
    ~name:"test"
    ~version:1
    ~bin_query:[%bin_type_class: unit]
    ~bin_response:[%bin_type_class: int]
    ~bin_error:[%bin_type_class: Nothing.t]
    ()
;;

let rpc_with_pushback =
  Rpc.Pipe_rpc.create
    ~name:"test-with-pushback"
    ~version:1
    ~bin_query:[%bin_type_class: unit]
    ~bin_response:[%bin_type_class: Bigstring.Stable.V1.t]
    ~bin_error:[%bin_type_class: Error.Stable.V2.t]
    ~client_pushes_back:()
    ()
;;

let with_server_and_client' ~rpc ~f ~on_writer =
  let implementation =
    Rpc.Pipe_rpc.implement_direct rpc (fun () () writer ->
      on_writer writer;
      Deferred.Result.return ())
  in
  let implementations =
    Rpc.Implementations.create_exn
      ~implementations:[ implementation ]
      ~on_unknown_rpc:`Raise
      ~on_exception:Log_on_background_exn
  in
  let%bind server =
    Rpc.Connection.serve
      ~implementations
      ~initial_connection_state:(fun (_ : [< Socket.Address.t ]) (_ : Rpc.Connection.t) ->
        ())
      ~where_to_listen:Tcp.Where_to_listen.of_port_chosen_by_os
      ()
  in
  let%bind () =
    Rpc.Connection.with_client
      (Tcp.Where_to_connect.of_inet_address (Tcp.Server.listening_on_address server))
      (fun connection -> f server connection)
    >>| Or_error.of_exn_result
    >>| ok_exn
  in
  Tcp.Server.close server
;;

let with_server_and_client group ~rpc ~f =
  with_server_and_client' ~rpc ~f ~on_writer:(fun writer ->
    Rpc.Pipe_rpc.Direct_stream_writer.Group.add_exn group writer)
;;

let%expect_test "[Direct_stream_writer.Expert.schedule_write] becomes determined if the \
                 connection is closed"
  =
  let saved_writer = ref None in
  let scheduled_response = Ivar.create () in
  with_server_and_client'
    ~rpc:rpc_with_pushback
    ~on_writer:(fun writer ->
      saved_writer := Some writer;
      (* We want a big enough response that just getting the pipe (and not reading any
         elements) will leave us with bytes in the sendq. So we make a big bigstring,
         schedule it 100 times, and keep the last deferred for when we can reuse the
         bigstring *)
      let response = Bigstring.create 1_000_000 in
      let buf =
        Bin_prot.Writer.to_bigstring [%bin_writer: Bigstring.Stable.V1.t] response
      in
      List.init 100 ~f:ignore
      |> List.fold ~init:None ~f:(fun last_scheduled_response () ->
        match
          Rpc.Pipe_rpc.Direct_stream_writer.Expert.schedule_write
            writer
            ~buf
            ~pos:0
            ~len:(Bigstring.length buf)
        with
        | `Closed -> last_scheduled_response
        | `Flushed { global = d } -> Some d)
      |> Ivar.fill_exn scheduled_response)
    ~f:(fun (_ : (Socket.Address.Inet.t, int) Tcp.Server.t) connection ->
      let%bind (_ : Bigstring.t Pipe.Reader.t), metadata =
        Rpc.Pipe_rpc.dispatch_exn rpc_with_pushback connection ()
      in
      let%bind () = Rpc.Connection.close connection in
      let writer = !saved_writer |> Option.value_exn in
      let%bind () = Rpc.Pipe_rpc.Direct_stream_writer.closed writer in
      let%bind scheduled_response = Ivar.read scheduled_response in
      let%bind () = Option.value_exn scheduled_response in
      print_endline "buffer released";
      [%expect {| buffer released |}];
      let%bind reason = Rpc.Pipe_rpc.close_reason metadata in
      print_s ([%sexp_of: Rpc.Pipe_close_reason.t] reason);
      [%expect
        {|
        (Error
         (Connection_closed
          ((("Connection closed by local side:" Rpc.Connection.close)
            (connection_description ("Client connected via TCP" 0.0.0.0:PORT))))))
        |}];
      return ())
;;

let%expect_test "a buffer given to [Direct_stream_writer.Expert.schedule_write] before \
                 the stream starts must not be released for reuse until the transport \
                 has flushed it"
  =
  let payload_len = 16 in
  let response = Bigstring.init payload_len ~f:(fun (_ : int) -> 'a') in
  let buf = Bin_prot.Writer.to_bigstring [%bin_writer: Bigstring.Stable.V1.t] response in
  let payload_pos = Bigstring.length buf - payload_len in
  with_server_and_client'
    ~rpc:rpc_with_pushback
    ~on_writer:(fun writer ->
      (* Put ~100MB of filler in front of the response we care about so that the transport
         cannot flush it until the client has read most of the filler. *)
      let filler = Bigstring.create 1_000_000 in
      let filler_buf =
        Bin_prot.Writer.to_bigstring [%bin_writer: Bigstring.Stable.V1.t] filler
      in
      for _ = 1 to 100 do
        match
          Rpc.Pipe_rpc.Direct_stream_writer.Expert.schedule_write
            writer
            ~buf:filler_buf
            ~pos:0
            ~len:(Bigstring.length filler_buf)
        with
        | `Flushed { global = (_ : unit Deferred.t) } -> ()
        | `Closed -> failwith "unexpectedly closed"
      done;
      (match
         Rpc.Pipe_rpc.Direct_stream_writer.Expert.schedule_write
           writer
           ~buf
           ~pos:0
           ~len:(Bigstring.length buf)
       with
       | `Closed -> failwith "unexpectedly closed"
       | `Flushed { global = released } ->
         (* As soon as the library says it's safe to reuse the buffer, overwrite the
            payload section of the buffer with 'b's. *)
         upon released (fun () ->
           Bigstring.memset buf ~pos:payload_pos ~len:payload_len 'b'));
      (* Close the DSW before the stream starts - this is the case in which a direct
         stream writer will continue to write to its transport even after it has been
         closed (because updates have been queued up and will be written after the stream
         starts even if the DSW was closed) *)
      Rpc.Pipe_rpc.Direct_stream_writer.close writer)
    ~f:(fun (_ : (Socket.Address.Inet.t, int) Tcp.Server.t) connection ->
      let%bind pipe, (_ : Rpc.Pipe_rpc.Metadata.t) =
        Rpc.Pipe_rpc.dispatch_exn rpc_with_pushback connection ()
      in
      let%bind updates = Pipe.to_list pipe in
      printf "received %d updates\n" (List.length updates);
      printf "last update payload: %s\n" (Bigstring.to_string (List.last_exn updates));
      (* The client (correctly) observes the bytes that were scheduled ('a's) even though
         we queued up a job to overwrite them with 'b's as soon as the buffer was
         released. *)
      [%expect
        {|
        received 101 updates
        last update payload: aaaaaaaaaaaaaaaa
        |}];
      return ())
;;

let%expect_test "[Direct_stream_writer.Expert.schedule_write] works if stopped before \
                 the implementation completes"
  =
  let%map () =
    with_server_and_client'
      ~rpc:rpc_with_pushback
      ~on_writer:(fun writer ->
        let response = Bigstring.create 1_000 in
        let buf =
          Bin_prot.Writer.to_bigstring [%bin_writer: Bigstring.Stable.V1.t] response
        in
        let (`Closed | `Flushed { global = (_ : unit Deferred.t) }) =
          Rpc.Pipe_rpc.Direct_stream_writer.Expert.schedule_write
            writer
            ~buf
            ~pos:0
            ~len:(Bigstring.length buf)
        in
        Rpc.Pipe_rpc.Direct_stream_writer.close writer)
      ~f:(fun (_ : (Socket.Address.Inet.t, int) Tcp.Server.t) connection ->
        let%bind pipe, (_ : Rpc.Pipe_rpc.Metadata.t) =
          Rpc.Pipe_rpc.dispatch_exn rpc_with_pushback connection ()
        in
        let%bind result = Pipe.read pipe in
        (match result with
         | `Eof -> raise_s [%sexp "Got EOF unexpectedly"]
         | `Ok data ->
           print_endline [%string "Got response of size %{Bigstring.length data#Int}"]);
        let%bind result = Pipe.read pipe in
        (match result with
         | `Ok _ -> raise_s [%sexp "Got more data unexpectedly"]
         | `Eof -> print_endline "Got EOF as expected");
        return ())
  in
  ();
  [%expect
    {|
    Got response of size 1000
    Got EOF as expected
    |}]
;;

let%expect_test "[Expert.schedule_write] done_ ivar filled on init error" =
  let flushed = ref None in
  let implementation =
    Rpc.Pipe_rpc.implement_direct rpc_with_pushback (fun () () writer ->
      let buf = Bigstring.create 100 in
      (match
         Rpc.Pipe_rpc.Direct_stream_writer.Expert.schedule_write
           writer
           ~buf
           ~pos:0
           ~len:100
       with
       | `Closed -> raise_s [%sexp "writer is closed"]
       | `Flushed { global = d } -> flushed := Some d);
      Deferred.Or_error.error_string "init error")
  in
  let implementations =
    Rpc.Implementations.create_exn
      ~implementations:[ implementation ]
      ~on_unknown_rpc:`Raise
      ~on_exception:Log_on_background_exn
  in
  let%bind server =
    Rpc.Connection.serve
      ~implementations
      ~initial_connection_state:(fun (_ : [< Socket.Address.t ]) (_ : Rpc.Connection.t) ->
        ())
      ~where_to_listen:Tcp.Where_to_listen.of_port_chosen_by_os
      ()
  in
  let%bind () =
    Rpc.Connection.with_client
      (Tcp.Where_to_connect.of_inet_address (Tcp.Server.listening_on_address server))
      (fun connection -> Rpc.Pipe_rpc.dispatch rpc_with_pushback connection () >>| ok_exn)
    >>| Or_error.of_exn_result
    >>| ok_exn
    >>| Or_error.iter_error ~f:(fun error -> print_s [%sexp (error : Error.t)])
  in
  [%expect {| "init error" |}];
  let () =
    match !flushed with
    | None -> raise_s [%message "[flushed] was not filled"]
    | Some d ->
      (* This would fail if the done_ ivar wasn't filled on init error *)
      Expect_test_helpers_core.require (Deferred.is_determined d)
  in
  Tcp.Server.close server
;;

let%expect_test "[Direct_stream_writer.Group]: [send_last_value_on_add] sends values \
                 written with [write] and [Expert.write]"
  =
  let group =
    Rpc.Pipe_rpc.Direct_stream_writer.Group.create_sending_last_value_on_add ()
  in
  with_server_and_client group ~rpc ~f:(fun _ connection ->
    let%bind pipe1, (_ : Rpc.Pipe_rpc.Metadata.t) =
      Rpc.Pipe_rpc.dispatch_exn rpc connection ()
    in
    let%bind () = Rpc.Pipe_rpc.Direct_stream_writer.Group.write group 0 in
    let%bind () = read_and_expect pipe1 ~expect:0 in
    let%bind pipe2, (_ : Rpc.Pipe_rpc.Metadata.t) =
      Rpc.Pipe_rpc.dispatch_exn rpc connection ()
    in
    let%bind () = read_and_expect pipe2 ~expect:0 in
    let value_to_write = 42 in
    let value_size = [%bin_size: int] value_to_write in
    let buf = Bigstring.create value_size in
    let (_ : int) = [%bin_write: int] buf ~pos:0 value_to_write in
    let%bind () =
      Rpc.Pipe_rpc.Direct_stream_writer.Group.Expert.write
        group
        ~buf
        ~pos:0
        ~len:value_size
    in
    let%bind () = read_and_expect pipe1 ~expect:value_to_write in
    let%bind () = read_and_expect pipe2 ~expect:value_to_write in
    let%bind pipe3, (_ : Rpc.Pipe_rpc.Metadata.t) =
      Rpc.Pipe_rpc.dispatch_exn rpc connection ()
    in
    let%bind () = read_and_expect pipe3 ~expect:value_to_write in
    Deferred.unit)
;;

let%expect_test "[Direct_stream_writer.Group]: [send_last_value_on_add] will save values \
                 written when there are no writers"
  =
  let group =
    Rpc.Pipe_rpc.Direct_stream_writer.Group.create_sending_last_value_on_add ()
  in
  let last_value = ref 0 in
  let write_and_record_last_value value =
    let%map () = Rpc.Pipe_rpc.Direct_stream_writer.Group.write group value in
    last_value := value
  in
  with_server_and_client group ~rpc ~f:(fun _ connection ->
    let%bind () = write_and_record_last_value 0 in
    let%bind pipe1, (_ : Rpc.Pipe_rpc.Metadata.t) =
      Rpc.Pipe_rpc.dispatch_exn rpc connection ()
    in
    let%bind () = read_and_expect pipe1 ~expect:!last_value in
    let%bind () = write_and_record_last_value 1 in
    let%bind () = read_and_expect pipe1 ~expect:!last_value in
    let () = Pipe.close_read pipe1 in
    let%bind () = Pipe.closed pipe1 in
    let%bind () =
      Deferred.repeat_until_finished () (fun () ->
        match Rpc.Pipe_rpc.Direct_stream_writer.Group.length group with
        | 0 -> return (`Finished ())
        | _ ->
          let%map () = Scheduler.yield_until_no_jobs_remain () in
          `Repeat ())
    in
    let%bind () = write_and_record_last_value 2 in
    let%bind pipe2, (_ : Rpc.Pipe_rpc.Metadata.t) =
      Rpc.Pipe_rpc.dispatch_exn rpc connection ()
    in
    let%bind () = read_and_expect pipe2 ~expect:!last_value in
    let%bind () = write_and_record_last_value 3 in
    let%bind () = read_and_expect pipe2 ~expect:!last_value in
    return ())
;;

let%expect_test "[Direct_stream_writer.Group]: [send_last_value_on_add] works with \
                 0-length values"
  =
  let rpc =
    Rpc.Pipe_rpc.create
      ~name:"test"
      ~version:1
      ~bin_query:[%bin_type_class: unit]
      ~bin_response:[%bin_type_class: Unit.Stable.V2.t]
      ~bin_error:[%bin_type_class: Nothing.t]
      ()
  in
  let group =
    Rpc.Pipe_rpc.Direct_stream_writer.Group.create_sending_last_value_on_add ()
  in
  with_server_and_client group ~rpc ~f:(fun _ connection ->
    let%bind pipe1, (_ : Rpc.Pipe_rpc.Metadata.t) =
      Rpc.Pipe_rpc.dispatch_exn rpc connection ()
    in
    let%bind () = Rpc.Pipe_rpc.Direct_stream_writer.Group.write group () in
    let%bind () = Pipe.read_exn pipe1 in
    let%bind pipe2, (_ : Rpc.Pipe_rpc.Metadata.t) =
      Rpc.Pipe_rpc.dispatch_exn rpc connection ()
    in
    let%bind () = Pipe.read_exn pipe2 in
    Deferred.unit)
;;

module%test [@name "[close_with_error]"] _ = struct
  let test ~on_writer =
    with_server_and_client'
      ~rpc
      ~on_writer
      ~f:(fun (_ : (Socket.Address.Inet.t, int) Tcp.Server.t) connection ->
        let%bind pipe, metadata = Rpc.Pipe_rpc.dispatch_exn rpc connection () in
        let%bind () =
          Pipe.iter_without_pushback pipe ~f:(fun i ->
            print_s [%message "update" ~_:(i : int)])
        in
        let%map reason = Rpc.Pipe_rpc.close_reason metadata in
        Expect_test_helpers_core.print_s
          ~hide_positions:true
          ~hide_paths:true
          ([%sexp_of: Rpc.Pipe_close_reason.t] reason))
  ;;

  let%expect_test "after the stream has started, closes it with the error" =
    let%map () =
      test ~on_writer:(fun writer ->
        Rpc.Pipe_rpc.Direct_stream_writer.write_without_pushback writer 1
        |> (ignore : [ `Ok | `Closed ] -> unit);
        upon (Rpc.Pipe_rpc.Direct_stream_writer.started writer) (fun () ->
          Rpc.Pipe_rpc.Direct_stream_writer.close_with_error
            writer
            (Error.of_string "went wrong mid-stream")))
    in
    [%expect
      {|
      (update 1)
      (Error (
        Uncaught_exn (
          (location "server-side pipe_rpc computation")
          (exn      "went wrong mid-stream"))))
      |}]
  ;;

  let%expect_test "before the stream has started, silently drops the error and the \
                   stream ends with a clean eof (see its documentation)"
    =
    let%map () =
      test ~on_writer:(fun writer ->
        Rpc.Pipe_rpc.Direct_stream_writer.close_with_error
          writer
          (Error.of_string "dropped error"))
    in
    [%expect {| Closed_remotely |}]
  ;;

  let%expect_test "on an already-closed writer, is a no-op" =
    let%map () =
      test ~on_writer:(fun writer ->
        Rpc.Pipe_rpc.Direct_stream_writer.write_without_pushback writer 1
        |> (ignore : [ `Ok | `Closed ] -> unit);
        upon (Rpc.Pipe_rpc.Direct_stream_writer.started writer) (fun () ->
          Rpc.Pipe_rpc.Direct_stream_writer.close writer;
          Rpc.Pipe_rpc.Direct_stream_writer.close_with_error
            writer
            (Error.of_string "error after close")))
    in
    [%expect
      {|
      (update 1)
      Closed_remotely
      |}]
  ;;
end
