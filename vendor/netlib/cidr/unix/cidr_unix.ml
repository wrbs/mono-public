open! Core

let of_unix_cidr cidr =
  Cidr.create
    ~base_address:(Core_unix.Cidr.base_address cidr |> Sockaddr_unix.Addr.of_inet_addr)
    ~bits:(Core_unix.Cidr.bits cidr)
;;

let to_unix_cidr t =
  Core_unix.Cidr.create
    ~base_address:(Cidr.base_address t |> Sockaddr_unix.Addr.to_inet_addr)
    ~bits:(Cidr.bits t)
;;
