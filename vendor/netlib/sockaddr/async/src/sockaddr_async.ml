open! Core
open! Async
open! Sockaddr
module Inet_addr = Unix.Inet_addr

let of_host_and_port_by_ip_or_name hp =
  Inet_addr.of_string_or_getbyname (Host_and_port.host hp)
  >>| fun inet_addr ->
  create ~addr:(Sockaddr_unix.Addr.of_inet_addr inet_addr) ~port:(Host_and_port.port hp)
;;

let addr_of_ip_or_name host =
  Inet_addr.of_string_or_getbyname host
  >>| fun inet_addr -> Sockaddr_unix.Addr.of_inet_addr inet_addr
;;

let to_inet t =
  Socket.Address.Inet.create (Sockaddr_unix.Addr.to_inet_addr (addr t)) ~port:(port t)
;;

let of_inet inet =
  create
    ~addr:(Socket.Address.Inet.addr inet |> Sockaddr_unix.Addr.of_inet_addr)
    ~port:(Socket.Address.Inet.port inet)
;;
