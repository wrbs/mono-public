open! Core
module Key_event = Redis.Key_event

let print ~classes ~events =
  print_endline (Key_event.notify_keyspace_events_config ~classes ~events)
;;

let%expect_test "every event on both notification classes" =
  print ~classes:Key_event.Notification_class.all ~events:Key_event.all;
  [%expect {| KE$ghntx |}]
;;

let%expect_test "one line per event, to show which events share a character" =
  List.iter Key_event.all ~f:(fun key_event ->
    let event = Key_event.to_string key_event in
    let config =
      Key_event.notify_keyspace_events_config ~classes:[] ~events:[ key_event ]
    in
    print_s [%message "" ~event ~config]);
  [%expect
    {|
    ((event del) (config g))
    ((event expire) (config g))
    ((event new) (config n))
    ((event expired) (config x))
    ((event set) (config $))
    ((event hset) (config h))
    ((event incrby) (config g))
    ((event xadd) (config t))
    |}]
;;

let%expect_test "subsets" =
  print ~classes:[ Keyspace ] ~events:[ `set ];
  [%expect {| K$ |}];
  print ~classes:[ Keyevent ] ~events:[ `set ];
  [%expect {| E$ |}];
  (* Deduplication *)
  print ~classes:[ Keyevent ] ~events:[ `del; `expire; `incrby ];
  [%expect {| Eg |}];
  (* Argument order does not affect the result *)
  print ~classes:[ Keyevent; Keyspace ] ~events:[ `xadd; `hset ];
  [%expect {| KEht |}];
  print ~classes:[ Keyspace; Keyevent ] ~events:[ `hset; `xadd ];
  [%expect {| KEht |}];
  (* Degenerate cases: Redis publishes nothing for either *)
  print ~classes:Key_event.Notification_class.all ~events:[];
  [%expect {| KE |}];
  print ~classes:[] ~events:Key_event.all;
  [%expect {| $ghntx |}]
;;
