open! Core

let test_cases = [ "0.0.0.0"; "255.255.255.255" ] |> List.map ~f:(fun ip -> ip, ip)

let%bench_fun ("Sockaddr.Addr.of_inet_addr" [@params ip = test_cases]) =
  let inet_addr = Core_unix.Inet_addr.of_string ip in
  fun () -> Sockaddr_unix.Addr.of_inet_addr inet_addr
;;

let%bench_fun ("Sockaddr.Addr.to_inet_addr" [@params ip = test_cases]) =
  let addr = Sockaddr.Addr.of_string ip in
  fun () -> Sockaddr_unix.Addr.to_inet_addr addr
;;
