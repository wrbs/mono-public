open! Core
open! Async
open! Import
module Streaming_initial_response = Rpc.State_rpc.Expert.Streaming_initial_response

[@@@alert "-expert_streaming_rpc"]

let read_bin_prot (reader : _ Bin_prot.Type_class.reader) buf ~pos =
  reader.read buf ~pos_ref:(ref pos)
;;

let initial_response bin_writer_response (initial : (_, Error.t) Result.t)
  : Streaming_initial_response.t
  =
  let buf =
    Bin_prot.Utils.bin_dump
      (Protocol.Stream_initial_message.bin_writer_t
         bin_writer_response
         Error.bin_writer_t)
      { unused_query_id = Protocol.Unused_query_id.singleton; initial }
  in
  let len = Bigstring.length buf in
  match initial with
  | Ok _ -> Initial_ok { buf; pos = 0; len }
  | Error (_ : Error.t) -> Initial_error { buf; pos = 0; len }
;;

let write_update ?(expected_result = `Ok) bin_writer writer update =
  let buf = Bin_prot.Utils.bin_dump bin_writer update in
  Rpc.Pipe_rpc.Direct_stream_writer.Expert.write_without_pushback
    writer
    ~buf
    ~pos:0
    ~len:(Bigstring.length buf)
  |> [%test_result: [ `Ok | `Closed ]] ~expect:expected_result
;;

module Fixed_rpcs = struct
  module Counting_pipe = struct
    let rpc =
      Rpc.Pipe_rpc.create
        ~name:"counting-pipe"
        ~version:1
        ~bin_query:bin_int
        ~bin_response:bin_int
        ~bin_error:Error.bin_t
        ()
    ;;

    let implementation =
      Rpc.Pipe_rpc.implement rpc (fun () query ->
        return (Ok (Pipe.of_list (List.init query ~f:Fn.id))))
    ;;
  end

  module Initial_user_error_pipe = struct
    let rpc =
      Rpc.Pipe_rpc.create
        ~name:"initial-user-error-pipe"
        ~version:1
        ~bin_query:bin_unit
        ~bin_response:bin_int
        ~bin_error:Error.bin_t
        ()
    ;;

    let implementation =
      Rpc.Pipe_rpc.implement rpc (fun () () ->
        return (Error (Error.of_string "rejected with a user-level error")))
    ;;
  end

  module Held_open_pipe = struct
    let rpc =
      Rpc.Pipe_rpc.create
        ~name:"held-open-pipe"
        ~version:1
        ~bin_query:bin_unit
        ~bin_response:bin_int
        ~bin_error:Error.bin_t
        ()
    ;;

    let implementation ~on_closed =
      Rpc.Pipe_rpc.implement_direct rpc (fun () () writer ->
        upon (Rpc.Pipe_rpc.Direct_stream_writer.closed writer) on_closed;
        don't_wait_for
          (let%map () = Rpc.Pipe_rpc.Direct_stream_writer.started writer in
           write_update bin_writer_int writer 0);
        return (Ok ()))
    ;;
  end

  module Close_with_error_pipe = struct
    let rpc =
      Rpc.Pipe_rpc.create
        ~name:"close-with-error-pipe"
        ~version:1
        ~bin_query:bin_unit
        ~bin_response:bin_int
        ~bin_error:Error.bin_t
        ()
    ;;

    let implementation =
      Rpc.Pipe_rpc.implement_direct rpc (fun () () writer ->
        don't_wait_for
          (let%map () = Rpc.Pipe_rpc.Direct_stream_writer.started writer in
           List.iter [ 1; 2 ] ~f:(fun i ->
             Rpc.Pipe_rpc.Direct_stream_writer.write_without_pushback writer i
             |> (ignore : [ `Ok | `Closed ] -> unit));
           (* We don't need to wait for flushes before [close_with_error] since after
              [started] is determined, writes and [close_with_error] all synchronously
              copy their messages into the transport's buffer. Flushing only matters for
              pushback. *)
           Rpc.Pipe_rpc.Direct_stream_writer.close_with_error
             writer
             (Error.of_string "went wrong mid-stream"));
        return (Ok ()))
    ;;
  end

  module Garbage_initial_pipe = struct
    let rpc =
      Rpc.Pipe_rpc.create
        ~name:"garbage-initial-pipe"
        ~version:1
        ~bin_query:bin_unit
        ~bin_response:bin_int
        ~bin_error:Error.bin_t
        ()
    ;;

    (* This must be an expert implementation since typed ones can't return a malformed
       initial response. *)
    let implementation =
      Rpc.State_rpc.Expert.implement_direct_for_tag_and_version
        ~rpc_tag:(Rpc.Pipe_rpc.name rpc)
        ~version:(Rpc.Pipe_rpc.version rpc)
        (fun () ~query_info:_ writer (_ : Bigstring.t) ~pos:(_ : int) ~len:(_ : int) ->
           Rpc.Pipe_rpc.Direct_stream_writer.close writer;
           (* A query id byte followed by an invalid [Result.t] tag byte. *)
           let buf = Bigstring.of_string "\000\005" in
           return
             (Streaming_initial_response.Initial_ok
                { buf; pos = 0; len = Bigstring.length buf }))
    ;;
  end

  module Counting_state = struct
    let rpc =
      Rpc.State_rpc.create
        ~name:"counting-state"
        ~version:1
        ~bin_query:bin_int
        ~bin_state:bin_int
        ~bin_update:bin_int
        ~bin_error:Error.bin_t
        ()
    ;;

    let implementation =
      Rpc.State_rpc.implement rpc (fun () query ->
        return (Ok (query, Pipe.of_list [ query + 1; query + 2 ])))
    ;;
  end

  module Unimplemented_pipe = struct
    let rpc =
      Rpc.Pipe_rpc.create
        ~name:"unimplemented-pipe"
        ~version:1
        ~bin_query:bin_unit
        ~bin_response:bin_int
        ~bin_error:Error.bin_t
        ()
    ;;
  end

  let implementations ~on_held_open_pipe_closed =
    [ Counting_pipe.implementation
    ; Initial_user_error_pipe.implementation
    ; Held_open_pipe.implementation ~on_closed:on_held_open_pipe_closed
    ; Close_with_error_pipe.implementation
    ; Garbage_initial_pipe.implementation
    ; Counting_state.implementation
    ]
  ;;

  let descriptions =
    List.map
      (implementations ~on_held_open_pipe_closed:ignore)
      ~f:Rpc.Implementation.description
    @ [ Rpc.Pipe_rpc.description Unimplemented_pipe.rpc ]
  ;;
end

let with_server_connection
  ?(additional_implementations = [])
  ?(on_held_open_pipe_closed = ignore)
  f
  =
  Test_helpers.with_rpc_server_connection
    ~server_implementations:
      (Fixed_rpcs.implementations ~on_held_open_pipe_closed @ additional_implementations)
    ~server_on_exception:(Raise_to_monitor Monitor.main)
    ~server_on_unknown_rpc:`Continue
    ()
    ~server_header:Test_helpers.Header.latest
    ~client_header:Test_helpers.Header.latest
    ~f:
      (fun
        ~client
        ~server:(_ : Rpc.Connection.t)
        ~s_to_c:(_ : Test_helpers.Tap.t)
        ~c_to_s:(_ : Test_helpers.Tap.t)
      -> f client)
;;
