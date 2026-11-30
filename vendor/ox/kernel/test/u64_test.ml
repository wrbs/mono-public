open! Base
open! Ox_kernel
open Stdio

let%expect_test "sexp_of" =
  let test n = print_s [%sexp (n : u64)] in
  test U64.min_value;
  [%expect {| 0 |}];
  test U64.max_value;
  [%expect {| 18446744073709551615 |}]
;;

[%%template
[@@@mode.default l = (global, local)]

let%expect_test "compare" =
  let min = U64.min_value in
  let max = U64.max_value in
  Expect_test_helpers_base.require (([%compare: u64] [@mode l]) min min = 0);
  Expect_test_helpers_base.require (([%compare: u64] [@mode l]) min max < 0);
  Expect_test_helpers_base.require (([%compare: u64] [@mode l]) max min > 0);
  Expect_test_helpers_base.require (([%compare: u64] [@mode l]) max max = 0)
;;

let%expect_test "equal" =
  let min = U64.min_value in
  let max = U64.max_value in
  Expect_test_helpers_base.require (([%equal: u64] [@mode l]) max max);
  Expect_test_helpers_base.require (([%equal: u64] [@mode l]) min max |> not);
  Expect_test_helpers_base.require (([%equal: u64] [@mode l]) max min |> not);
  Expect_test_helpers_base.require (([%equal: u64] [@mode l]) min min)
;;]

let%expect_test "to_int_exn" =
  let test n = U64.to_int_exn (U64.of_int_exn n) in
  print_s [%sexp (test 0 : int)];
  [%expect {| 0 |}];
  (* Since [Int.max_value] has different values on different backends, we check here that
     [Int.max_value] round-tripped instead of printing it. *)
  Expect_test_helpers_base.require_equal (module Int) (test Int.max_value) Int.max_value
;;

let%expect_test "to_int_exn errors" =
  let test ~(here : [%call_pos]) () =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore (U64.to_int_exn U64.max_value : int))
  in
  test ();
  [%expect {| (Failure "U64.to_int_exn got u64 out of range: 18446744073709551615") |}]
;;

let%expect_test "of_int_exn" =
  let test n = [%sexp (U64.of_int_exn n : u64)] in
  print_s (test 0);
  [%expect {| 0 |}];
  (* Since [Int.max_value] has different values on different backends, we check here that
     the [u64] we got back has the same sexp as [Int.max_value] round-tripped instead of
     printing it. *)
  Expect_test_helpers_base.require_equal
    (module Sexp)
    (test Int.max_value)
    [%sexp (Int.max_value : int)]
;;

let%expect_test "of_int_exn errors" =
  let test ~(here : [%call_pos]) n =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore (U64.of_int_exn n : u64))
  in
  test (-1);
  [%expect {| (Failure "U64.of_int_exn got integer out of range: -1") |}]
;;
