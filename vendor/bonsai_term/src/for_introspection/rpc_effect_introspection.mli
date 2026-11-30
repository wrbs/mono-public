open! Core
open Bonsai_introspection_protocol

val install : unit -> unit
val set_log : (string -> unit) -> unit
val set_recording : bool -> unit
val pop_events : unit -> Rpc_effect_protocol.Event.Stable.t list
