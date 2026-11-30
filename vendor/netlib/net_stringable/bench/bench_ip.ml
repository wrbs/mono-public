open! Core
module Reference = Net_stringable_test.Reference_implementation

let%bench_fun "Reference.To_string.ip_to_string" =
  let addr = Reference.Of_string.ip_of_string "255.255.255.255" in
  fun () -> Reference.To_string.ip_to_string addr
;;

let%bench_fun "Reference.Of_string.ip_of_string" =
  fun () -> Reference.Of_string.ip_of_string "255.255.255.255"
;;

let%bench_fun "Core_unix.Inet_addr.to_string" =
  let addr = Core_unix.Inet_addr.of_string "255.255.255.255" in
  fun () -> Core_unix.Inet_addr.to_string addr
;;

let%bench_fun "Core_unix.Inet_addr.of_string" =
  fun () -> Core_unix.Inet_addr.of_string "255.255.255.255"
;;

let%bench_fun "Net_stringable.To_string.ip_to_string" =
  let addr = Net_stringable.Of_string.ip_of_string "255.255.255.255" in
  fun () -> Net_stringable.To_string.ip_to_string addr
;;

let%bench_fun "Net_stringable.Of_string.ip_of_string" =
  fun () -> Net_stringable.Of_string.ip_of_string "255.255.255.255"
;;
