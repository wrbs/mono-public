open! Core
open! Async
open! Sockaddr

val of_host_and_port_by_ip_or_name : Host_and_port.t -> t Deferred.t
val addr_of_ip_or_name : string -> Addr.t Deferred.t
val to_inet : t -> Socket.Address.Inet.t
val of_inet : Socket.Address.Inet.t -> t
