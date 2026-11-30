open! Core

(** This module contains the previous implementations of the Sockaddr.Addr and cidr
    serializers. They are used to compare correctness as a reference implementation, as
    well as a benchmarking reference in the net_stringable_bench module. *)

module To_string : sig
  val ip_to_string : Int63.t -> string
  val cidr_to_string : Int63.t -> string
end

module Of_string : sig
  val ip_of_string : string -> Int63.t
  val cidr_of_string : string -> Int63.t
end
