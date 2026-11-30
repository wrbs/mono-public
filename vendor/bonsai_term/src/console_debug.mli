open! Core

(** A first-class [Async_log] logger for print-style debugging with ppx_log:

    {[
      [%log.t Bonsai_term.Debug.logger "message" (x : int)]
    ]}

    Messages are written to stderr, or to the in-app Console in devtools-enabled apps. *)
val logger : Async_log_kernel.Log.t

(** [log message] is an effect that logs [message] via [logger]. *)
val log : string -> unit Effect.t

(** Like [log], for a sexp. *)
val log_s : Sexp.t -> unit Effect.t

module Private : sig
  module Message : sig
    type t =
      { time : Time_float.t
      ; level : Async_log_kernel.Level.t option
      ; message : string
      }

    (** ["HH:MM:SS.mmm"] *)
    val ofday_string : t -> string
  end

  val messages : Message.t list Bonsai.t

  (** Moves buffered messages into [messages]. *)
  val flush_now : unit -> unit

  (** Routes subsequent messages to the devtools Console instead of stderr. *)
  val enable_console : ?max_console_messages:int -> unit -> unit

  (** Routes subsequent messages from [Log.Global] to the devtools Console until
      [disable_console] is called. Without global log capture, messages will be sent to
      the existing global-log outputs (stderr by default), which may corrupt full-screen
      terminal displays. *)
  val capture_global_log : unit -> unit

  (** Restores stderr, global-log, and [debug_node] routing, and resets Console state. *)
  val disable_console : unit -> unit
end
