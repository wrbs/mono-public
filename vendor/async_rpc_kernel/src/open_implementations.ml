open! Core
open! Async_kernel
open! Import

type t =
  { mutable count : int
  ; no_open_queries_event : ((unit, read_write) Bvar.t[@sexp.opaque])
  }
[@@deriving sexp_of]

let create ~no_open_queries_event = { count = 0; no_open_queries_event }
let count t = t.count
let increment t = t.count <- t.count + 1

let decrement t =
  t.count <- t.count - 1;
  if t.count = 0 then Bvar.broadcast t.no_open_queries_event ()
;;
