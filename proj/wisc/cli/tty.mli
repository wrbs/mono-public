open! Core
open! Async

val create : string -> baud:int -> (Reader.t * Writer.t) Async.Deferred.t
