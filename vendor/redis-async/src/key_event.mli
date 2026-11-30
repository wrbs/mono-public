(** Key events that you may ask Redis to inform you of
    https://redis.io/docs/latest/develop/pubsub/keyspace-notifications/

    This variant is incomplete and is intended to be added to as needed. *)

open! Core

type t =
  [ `del (** DEL generates a del event for every deleted key. *)
  | `expire
    (** EXPIRE and all its variants (PEXPIRE, EXPIREAT, PEXPIREAT) generate an expire
        event when called with a positive timeout (or a future timestamp). Note that when
        these commands are called with a negative timeout value or timestamp in the past,
        the key is deleted and only a del event is generated instead. *)
  | `new_ (** Every time a new key is added to the data set, a new event is generated. *)
  | `expired
    (** Every time a key with a time to live associated is removed from the data set
        because it expired, an expired event is generated. *)
  | `set
    (** Every time set, setex, setnx, or getset is called, a set event is generated. *)
  | `hset (** Every time hset, hsetnx, or hmset is called, an hset event is generated. *)
  | `incrby (** incr, decr, incrby, decrby *)
  | `xadd (** xadd *)
  ]
[@@deriving sexp_of, enumerate, string]

(** Which family of channels Redis publishes on. With neither, it publishes nothing.

    There's an assumption here that multiple database numbers are not in use. *)
module Notification_class : sig
  type t =
    | Keyspace
    | Keyevent
  [@@deriving sexp_of, enumerate]

  (** The topic prefix for key notifications: either "__keyspace@0__:" or
      "__keyevent@0__:" *)
  val topic_prefix : t -> string

  (** How long the topic prefix is: 15 characters *)
  val prefix_length : int
end

(** A [notify-keyspace-events] configuration value enabling exactly [events] on exactly
    [classes]. Prefer this over assembling the characters by hand: several events share a
    character, and Redis's [A] shorthand is not [all], as it omits new-key events.

    Redis reorders the value when it stores it, so a [CONFIG GET] response cannot be
    compared against this string directly. *)
val notify_keyspace_events_config
  :  classes:Notification_class.t list
  -> events:t list
  -> string
