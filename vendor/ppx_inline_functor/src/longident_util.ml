open! Base
open Ppxlib
include Longident

[%%rederive
  type t = Longident.t =
    | Lident of string
    | Ldot of t * string
    | Lapply of t * t
  [@@deriving hash]]

let root lident =
  let parts =
    try flatten_exn lident with
    | Invalid_argument _ -> []
  in
  match parts with
  | [] -> None
  | root :: rest -> Some (root, rest)
;;

let concat_exn parts =
  let hd = List.hd_exn parts in
  let tl = List.tl_exn parts in
  List.fold tl ~init:(Lident hd) ~f:(fun acc part -> Ldot (acc, part))
;;
