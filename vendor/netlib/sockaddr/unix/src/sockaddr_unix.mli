@@ portable

open! Core

module Addr : sig
  val to_inet_addr : Sockaddr.Addr.t -> Core_unix.Inet_addr.t
  val of_inet_addr : Core_unix.Inet_addr.t -> Sockaddr.Addr.t
end

val to_unix_sockaddr : Sockaddr.t -> Core_unix.sockaddr
val of_unix_sockaddr_exn : Core_unix.sockaddr -> Sockaddr.t

module Syscall_result : Core_unix.Syscall_result.S with type ok_value := Sockaddr.t
