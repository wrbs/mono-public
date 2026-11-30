open! Core
open! Async
open Async_rpc_kernel

let get_client ?(server_connection_state = const ()) implementations =
  let implementations =
    Rpc.Implementations.create_exn
      ~implementations
      ~on_unknown_rpc:`Raise
      ~on_exception:Log_on_background_exn
  in
  let r1, w1 = Pipe.create () in
  let r2, w2 = Pipe.create () in
  let t1 = Pipe_transport.create Pipe_transport.Kind.string r1 w2 in
  let t2 = Pipe_transport.create Pipe_transport.Kind.string r2 w1 in
  let%map (_server : Rpc.Connection.t) =
    Rpc.Connection.create ~implementations ~connection_state:server_connection_state t1
    >>| Result.ok_exn
  and client = Rpc.Connection.create ~connection_state:(const ()) t2 >>| Result.ok_exn in
  client
;;
