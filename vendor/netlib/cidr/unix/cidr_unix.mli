open! Core

val of_unix_cidr : Core_unix.Cidr.t -> Cidr.t
val to_unix_cidr : Cidr.t -> Core_unix.Cidr.t
