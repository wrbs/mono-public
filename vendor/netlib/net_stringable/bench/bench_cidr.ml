open! Core
module Reference = Net_stringable_test.Reference_implementation

let%bench_fun "Reference.To_string.cidr_to_string" =
  let cidr = Reference.Of_string.cidr_of_string "255.255.255.255/32" in
  fun () -> Reference.To_string.cidr_to_string cidr
;;

let%bench_fun "Reference.Of_string.cidr_of_string" =
  fun () -> Reference.Of_string.cidr_of_string "255.255.255.255/32"
;;

let%bench_fun "Core_unix.Cidr.to_string" =
  let cidr = Core_unix.Cidr.of_string "255.255.255.255/32" in
  fun () -> Core_unix.Cidr.to_string cidr
;;

let%bench_fun "Core_unix.Cidr.of_string" =
  fun () -> Core_unix.Cidr.of_string "255.255.255.255/32"
;;

let%bench_fun "Net_stringable.To_string.cidr_to_string" =
  let cidr = Net_stringable.Of_string.cidr_of_string "255.255.255.255/32" in
  fun () -> Net_stringable.To_string.cidr_to_string cidr
;;

let%bench_fun "Net_stringable.Of_string.cidr_of_string" =
  fun () -> Net_stringable.Of_string.cidr_of_string "255.255.255.255/32"
;;
