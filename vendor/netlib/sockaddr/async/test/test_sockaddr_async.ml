open! Core
open! Async
open! Expect_test_helpers_core
open! Expect_test_helpers_async
open! Sockaddr
open! Sockaddr_async
open! Sockaddr_test.Test_sockaddr

let debug = false

let%expect_test _ =
  List.iter sockaddrs ~f:(fun sockaddr ->
    let inet = Sockaddr_async.to_inet sockaddr in
    let round_trip = Sockaddr_async.of_inet inet in
    require
      (Sockaddr.equal sockaddr round_trip)
      ~if_false_then_print_s:
        (lazy
          [%message
            "inet round-trip failed"
              (sockaddr : Sockaddr.t)
              (inet : Socket.Address.Inet.t)
              (round_trip : Sockaddr.t)]));
  [%expect {| |}];
  return ()
;;

let%test_unit _ =
  let saddrs =
    [ "128.2.220.240", 20
    ; "127.0.0.1", 14000
    ; "0.0.0.0", 0
    ; "239.0.0.1", 14001
    ; "255.255.255.255", 65535
    ; "1.1.1.1", 1
    ]
  in
  List.iter saddrs ~f:(fun (host, port) ->
    if debug then Core.printf "ip=%s\n%!" host;
    let t = create ~addr:(Addr.of_string host) ~port in
    (* extract the host and port. *)
    let host1 = Addr.to_string (addr t) in
    let port1 = Sockaddr.port t in
    [%test_result: string * int] ~expect:(host, port) (host1, port1);
    (* test sexp roundtrips. *)
    let s = sexp_of_t t in
    if debug then Core.printf "\tsexp %s\n%!" (Sexp.to_string_hum s);
    let t_from_sexp = t_of_sexp s in
    [%test_result: t] ~expect:t t_from_sexp;
    (* test host and port roundtrip. *)
    let hp = to_host_and_port t in
    let t_from_hp = of_host_and_port_by_ip_only_exn hp in
    [%test_result: t] ~expect:t t_from_hp;
    (* test string roundtrip *)
    let str = to_string t in
    let t_from_string = of_string str in
    [%test_result: t] ~expect:t t_from_string;
    [%test_result: string] ~expect:(sprintf "%s:%d" host port) str;
    (* test int roundtrip *)
    let str = to_int_exn t in
    let t_from_int = of_int_exn str in
    [%test_result: t] ~expect:t t_from_int;
    (* test inet roundtrip *)
    let inet = to_inet t in
    let t_from_inet = of_inet inet in
    [%test_result: t] ~expect:t t_from_inet)
;;
