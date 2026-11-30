(** Used to count the one-shot Rpc queries whose implementations a connection is currently
    running. *)

open! Core
open! Async_kernel
open! Import

type t [@@deriving sexp_of]

val create : no_open_queries_event:(unit, read_write) Bvar.t -> t
val count : t -> int
val increment : t -> unit

(** Broadcasts [no_open_queries_event] if the count reaches zero. *)
val decrement : t -> unit
