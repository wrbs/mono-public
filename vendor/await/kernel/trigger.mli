@@ portable

open! Base

(** A trigger represents the ability to await for or react to a signal.

    To use a trigger, one {!create}s a trigger and arranges for {{!Source.signal}
    [signal]} to be called on the {!source} of the trigger.

    To use a trigger to react to a signal, one may call {!on_signal} to register a
    callback with the trigger. Only a single callback can be registered with each trigger.
    Because the registered callback may be called from an unknown context, the callback
    should be essentially wait-free and should not raise exceptions.

    The most common way to use a trigger is to await on it with an {!Await.t}. To do so,
    one must not register an action with the sink: the scheduler will instead register its
    own callback to resume the awaiter. *)

module Source : sig
  (** Source for signaling a trigger. *)

  (** [t] is the type of sources of triggers. A source can be used to signal the
      associated trigger. *)
  type t : value mod contended non_float portable unyielding

  (** [same l r] determines whether [l] and [r] are the one and the same trigger. *)
  val same : t @ local -> t @ local -> bool

  (** [signal t] signals [t], running the callback registered with {{!on_signal}
      [on_signal t ~f c]} if it exists. If [t] is already signalled then [signal t] does
      nothing. *)
  val signal : t @ local -> unit

  (** [is_signalled t] is [true] if [t] has been signalled and [false] if it is
      unsignalled. *)
  val is_signalled : t @ local -> bool

  module For_testing : sig
    (** [signal_if_awaiting t] signals [t] only if the [t] is in the waiting state. This
        is intended for testing / benchmarking the overheads of await implementations and
        should not be used in other contexts. *)
    val signal_if_awaiting : t @ local -> unit
  end
end

(** [t] is the type of triggers. A sink can be used to register a callback with the
    associated trigger. *)
type t : value mod contended non_float portable unyielding

(** [is_signalled t] is [true] if [t] has been signalled and [false] if it is unsignalled. *)
val is_signalled : t @ local -> bool

module Awaiting : sig
  (** Preallocated awaiting state values for triggers. *)

  type ('c : value mod aliased contended many portable)
       t :
       value mod aliased contended many portable

  (** [create ~f c] allocates an awaiting state value, which will result in [f c] being
      called when {{!set_awaiting} set to a trigger} and signalled. *)
  val create
    : ('c : value mod aliased contended many portable).
    f:('c -> unit) @ global portable -> 'c -> 'c t
end

module Set_or_already_signalled : sig
  type 'c t =
    | Already_signalled
    | Set of 'c
  [@@or_null] [@@deriving sexp_of ~stackify, equal ~localize]
end

(** [set_awaiting t awaiting] tries to set the trigger [t] to the [awaiting] state. If
    successful, returns [Set c], with the [c] value passed to {{!Awaiting.create}
    [Awaiting.create ~f c]} when the [awaiting] state was created. Otherwise returns
    [Already_signalled].

    @raise Failure in case the trigger was already in the awaiting state. *)
val set_awaiting : t @ local -> 'c Awaiting.t -> 'c Set_or_already_signalled.t
[@@zero_alloc]

(** [on_signal t ~f c] registers [f c] to be run when [t] is signalled. It is [Null] if
    [t] was unsignalled and the function was registered. It is [This c] if [t] was already
    signalled and so the function was not registered.

    Only one callback can be registered with a trigger: [on_signal t f c] raises [Failure]
    if [t] already has a registered callback.

    Note that trigger actions in general must not raise; concurrency primitives using
    triggers will not enforce this, and it is up to the user of the Trigger API to ensure
    that actions do not raise. *)
val on_signal
  :  t @ local
  -> f:('c @ contended once portable unique -> unit) @ global once portable
  -> 'c @ contended once portable unique
  -> 'c or_null @ contended once portable unique

module Dropped_or_already_signalled : sig
  type t =
    | Already_signalled
    | Dropped
  [@@deriving sexp_of ~stackify, equal ~localize]
end

(** [drop t] unregisters the callback registered with [t] and marks [t] as signalled. It
    is [Dropped] if [t] was previously unsignalled and a callback was successfully
    unregistered. It is [Already_signalled] if [t] was already signalled.

    This should only be used after a callback has been registered: [drop t] raises
    [Failure] if [t] is unsignalled and there was no registered callback. *)
val drop : t @ local -> Dropped_or_already_signalled.t

(** [create ()] creates a new unsignalled trigger.

    If a trigger is potentially added to a cancellation or termination token, then the
    trigger must be used. To use a trigger, either {!Source.signal} or {!drop} must be
    called on it. *)
val create : unit -> t

(** [create_with_action ~f c] creates a new trigger that already has the given [f] and
    resource [c] registered with it.

    If a trigger is potentially added to a cancellation or termination token, then the
    trigger must be used. To use a trigger, either {!Source.signal} or {!drop} must be
    called on it.

    Equivalent to:
    {[
      let create_with_action ~f c =
        let trigger = create () in
        let _ : bool = on_signal trigger ~f c in
        trigger
      ;;
    ]}

    Note that trigger actions in general must not raise; concurrency primitives using
    triggers will not enforce this, and it is up to the user of the Trigger API to ensure
    that actions do not raise. *)
val create_with_action
  :  f:('c @ contended once portable unique -> unit) @ global once portable
  -> 'c @ contended once portable unique
  -> t

(** [source t] returns the associated source of the trigger [t]. *)
val%template source : t @ m -> Source.t @ m
[@@mode m = (global, local)]
