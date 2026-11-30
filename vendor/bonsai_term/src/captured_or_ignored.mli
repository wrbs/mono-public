open! Core

(** [Captured_or_ignored.t] is a tiny utility type meant to help libraries and apps
    represent "event capturing".

    - [ Ignored  ] represents a handler ignoring an event / it being a no-op.
    - [ Captured ] represents a handler that "used" the event.

    You can "propagate" by using the [Let_syntax] module that we have. e.g.

    {[
      fun (event : Event.t) ->
        let%bind.Captured_or_ignored () = child_handler event in
        match event with
        | Key_press { key = ASCII 'C'; mods = [ Ctrl ] } ->
          Captured_or_ignored.capture exit
        | _ -> Captured_or_ignored.ignore
    ]}

    In the above example, if [child_handler] handles [Ctrl-C], it will "win" and the
    parent handler will _not_ handle [Ctrl-C]. If the child does not handle [Ctrl-C], it
    will be handled by the parent.

    {[
      fun (event : Event.t) ->
        match event with
        | Key_press { key = ASCII 'D'; mods = [ Ctrl ] } ->
          Captured_or_ignored.capture handle_ctrl_d
        | _ ->
          let%bind.Captured_or_ignored () = child_handler event in
          (match event with
           | Key_press { key = ASCII 'C'; mods = [ Ctrl ] } ->
             Captured_or_ignored.capture exit
           | _ -> Captured_or_ignored.ignore)
    ]}

    In the above example, the [Ctrl-D] from the parent will be handled unconditionally.

    The semantics of the [let%bind.Captured_or_ignored] are that it will "stop" at the
    first handler that returns [Captured].

    NOTE: For debugging purposes, you can use the [sexp_of_t] which will let you know the
    location of where the event was "captured". *)
type t [@@deriving sexp_of]

(** [any ts] returns [Captured] if at least one [t] in [ts] was captured. *)
val any : t Nonempty_list.t -> t

(** NOTE: you can use [capture] and [ignore] to express the "ignored" vs. "captured"
    decisions. *)
val capture : here:[%call_pos] -> unit Effect.t -> t Effect.t

val ignore : t Effect.t
val captured : here:[%call_pos] -> unit -> t
val ignored : t

(** Returns the source positions recorded when an event was captured, innermost first, or
    [None] when it was ignored. *)
val positions : t -> Source_code_position.t Nonempty_list.t option

(** Appends a forwarding location to a captured event. This is a no-op for ignored events. *)
val add_context : here:[%call_pos] -> t -> t

module Let_syntax : sig
  module Let_syntax : sig
    val bind : t Effect.t -> f:(unit -> t Effect.t) -> t Effect.t
    val map : t Effect.t -> f:(unit -> t) -> t Effect.t
  end
end
