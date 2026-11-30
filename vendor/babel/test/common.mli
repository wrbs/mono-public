open! Core
open! Async
open Async_rpc_kernel

val get_client
  :  ?server_connection_state:(Rpc.Connection.t -> unit)
  -> unit Rpc.Implementation.t list
  -> Rpc.Connection.t Deferred.t
