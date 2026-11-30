open! Core
open! Async
open! Sockaddr_async

let%bench_fun "Sockaddr_async.of_inet 0.0.0.0:0" =
  let inet = `Inet (Unix.Inet_addr.of_string "0.0.0.0", 0) in
  fun () -> Sockaddr_async.of_inet inet
;;

let%bench_fun "Sockaddr_async.of_inet 255.255.255.255:65535" =
  let inet = `Inet (Unix.Inet_addr.of_string "255.255.255.255", 65535) in
  fun () -> Sockaddr_async.of_inet inet
;;

let%bench_fun "Sockaddr_async.to_inet 0.0.0.0:0" =
  let addr = Sockaddr.of_string "0.0.0.0:0" in
  fun () -> Sockaddr_async.to_inet addr
;;

let%bench_fun "Sockaddr_async.to_inet 255.255.255.255:65535" =
  let addr = Sockaddr.of_string "255.255.255.255:65535" in
  fun () -> Sockaddr_async.to_inet addr
;;
