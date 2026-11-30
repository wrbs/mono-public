open! Core
open Bonsai_introspection_protocol

(** The instrumentation the [Bonsai_term] driver installs by default.

    All capture state is shared by every driver in the process that uses this
    instrumentation. If more than one driver is live in the same process, recording will
    affect all of them, and events from every driver will be interleaved in the same
    queues. *)
val instrumentation : unit -> Bonsai_driver.Instrumentation.Packed.t

(** Turn profiling capture on/off. Takes effect on the next stabilization. *)
val set_profiling_recording : bool -> unit

(** Drains queued performance measurements. *)
val pop_profiling_events : unit -> Bonsai_bug_protocol.Versioned_message.t

(** Turn Action Logger capture on/off. Takes effect on the next stabilization. *)
val set_action_logger_recording : bool -> unit

(** Drains queued Action Logger entries. *)
val pop_action_logger_events : unit -> Action_logger_protocol.Versioned_message.t

(** Turn incremental-node capture on/off. Unlike [set_profiling_recording], this takes
    effect immediately. *)
val set_incr_node_recording : bool -> unit

(** Drains queued incremental-node-creation events. *)
val pop_incr_node_events : unit -> Incr_node_protocol.Event.Stable.t list

(** Turn [Rpc_effect] capture on/off, for the RPC Effect Inspector tab. *)
val set_rpc_effect_recording : bool -> unit

(** Drains queued [Rpc_effect] events. *)
val pop_rpc_effect_events : unit -> Rpc_effect_protocol.Event.Stable.t list

(** Where to send diagnostics about RPC responses that the RPC Effect Inspector could not
    match up with a dispatch. Only messages produced while recording is on are sent. *)
val set_rpc_effect_log : (string -> unit) -> unit
