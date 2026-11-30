open! Core
open! Async
open! Wisc

type t

val create_exn : tty_path:string -> (t * output:U16.t Pipe.Reader.t) Deferred.t
val run_command : t -> 'a Driver.Control_command.t -> 'a Deferred.t
val flushed : t -> unit Deferred.t

include Driver.Control_functions.S with type t := t and type 'a res := 'a Deferred.t

val command : Command.t
