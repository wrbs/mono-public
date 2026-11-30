open! Core
open! Expect_test_helpers_core

let addrs =
  [ "0.0.0.0"; "10.0.0.0"; "127.0.0.1"; "192.168.1.1"; "255.255.255.255" ]
  |> List.map ~f:Sockaddr.Addr.of_string
;;

let%expect_test _ =
  List.iter addrs ~f:(fun addr ->
    let inet_addr = Sockaddr_unix.Addr.to_inet_addr addr in
    let round_trip = Sockaddr_unix.Addr.of_inet_addr inet_addr in
    require
      (Sockaddr.Addr.equal addr round_trip)
      ~if_false_then_print_s:
        (lazy
          [%message
            "inet_addr round-trip failed"
              (addr : Sockaddr.Addr.t)
              (inet_addr : Core_unix.Inet_addr.t)
              (round_trip : Sockaddr.Addr.t)]);
    let string = Sockaddr.Addr.to_string addr in
    let inet_addr_from_string = Core_unix.Inet_addr.of_string string in
    require
      (Core_unix.Inet_addr.equal inet_addr inet_addr_from_string)
      ~if_false_then_print_s:
        (lazy
          [%message
            "did not get the expected inet_addr"
              (addr : Sockaddr.Addr.t)
              (string : string)
              (inet_addr : Core_unix.Inet_addr.t)
              (inet_addr_from_string : Core_unix.Inet_addr.t)]));
  [%expect {| |}]
;;

let%test_unit "Round trip conversion to Unix.inet_addr is identity" =
  let open Sockaddr.Addr in
  let open Sockaddr_unix.Addr in
  Quickcheck.test
    Sockaddr.Addr.quickcheck_generator
    ~sexp_of:[%sexp_of: t]
    ~f:(fun addr -> [%test_result: t] (of_inet_addr (to_inet_addr addr)) ~expect:addr)
;;

let%test_unit "Round trip conversion to Unix.sockaddr is identity" =
  let open Sockaddr in
  let open Sockaddr_unix in
  Quickcheck.test Sockaddr.quickcheck_generator ~sexp_of:[%sexp_of: t] ~f:(fun addr ->
    [%test_result: t] (of_unix_sockaddr_exn (to_unix_sockaddr addr)) ~expect:addr)
;;
