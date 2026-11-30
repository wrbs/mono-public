open! Core

type t =
  [ `del
  | `expire
  | `new_ [@rename "new"]
  | `expired
  | `set
  | `hset
  | `incrby
  | `xadd
  ]
[@@deriving sexp_of, enumerate, string ~capitalize:"snake_case"]

module Notification_class = struct
  type t =
    | Keyspace
    | Keyevent
  [@@deriving sexp_of, enumerate, compare]

  let config_char = function
    | Keyspace -> 'K'
    | Keyevent -> 'E'
  ;;

  let topic_prefix = function
    | Keyspace -> "__keyspace@0__:"
    | Keyevent -> "__keyevent@0__:"
  ;;

  let prefix_length = 15
end

(* https://redis.io/docs/latest/develop/pubsub/keyspace-notifications/#configuration.
   Several events share a character. *)
let config_char = function
  | `del -> 'g'
  | `expire -> 'g'
  | `new_ -> 'n'
  | `expired -> 'x'
  | `set -> '$'
  | `hset -> 'h'
  | `incrby -> 'g'
  | `xadd -> 't'
;;

let notify_keyspace_events_config ~classes ~events =
  let class_chars =
    List.dedup_and_sort classes ~compare:[%compare: Notification_class.t]
    |> List.map ~f:Notification_class.config_char
  in
  let event_chars =
    List.map events ~f:config_char |> List.dedup_and_sort ~compare:[%compare: char]
  in
  String.of_char_list (class_chars @ event_chars)
;;
