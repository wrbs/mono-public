open! Base
open! Ox_kernel
open Stdio
module _ : Int_intf.Unsigned.S [@kind bits16] = U16
module _ = Test_against_int64.Test_sign_agnostic [@kind bits16] (U16)
module _ = Test_against_int64.Test_unsigned [@kind bits16] (U16)
module _ = Checked_operations_test.Test_unsigned [@kind bits16] (U16)

[%%template
[@@@alloc.default a = (heap, stack)]

let%expect_test "sexp_of" =
  let test n = print_s (Sexp.globalize ([%sexp (n : u16)] [@alloc a])) in
  test U16.min_value;
  [%expect {| 0 |}];
  test U16.max_value;
  [%expect {| 65535 |}]
;;]

let%expect_test "of_sexp" =
  let test s = print_s [%sexp ([%of_sexp: u16] (Atom s) : u16)] in
  test "0";
  [%expect {| 0 |}];
  test "65535";
  [%expect {| 65535 |}]
;;

let%expect_test "of_sexp errors" =
  let test ~(here : [%call_pos]) s =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore ([%of_sexp: u16] s : u16))
  in
  test (List []);
  [%expect {| (Of_sexp_error "int64_of_sexp: atom needed" (invalid_sexp ())) |}];
  let test ~(here : [%call_pos]) s = test ~here (Atom s) in
  test "-1";
  [%expect
    {|
    (Of_sexp_error
     "U16.of_i64_exn got integer out of range: -1"
     (invalid_sexp -1))
    |}];
  test "65536";
  [%expect
    {|
    (Of_sexp_error
     "U16.of_i64_exn got integer out of range: 65536"
     (invalid_sexp 65536))
    |}]
;;

[%%template
[@@@mode.default l = (global, local)]

let%expect_test "compare" =
  let min = U16.min_value in
  let max = U16.max_value in
  Expect_test_helpers_base.require (([%compare: u16] [@mode l]) min min = 0);
  Expect_test_helpers_base.require (([%compare: u16] [@mode l]) min max < 0);
  Expect_test_helpers_base.require (([%compare: u16] [@mode l]) max min > 0);
  Expect_test_helpers_base.require (([%compare: u16] [@mode l]) max max = 0)
;;

let%expect_test "equal" =
  let min = U16.min_value in
  let max = U16.max_value in
  Expect_test_helpers_base.require (([%equal: u16] [@mode l]) max max);
  Expect_test_helpers_base.require (([%equal: u16] [@mode l]) min max |> not);
  Expect_test_helpers_base.require (([%equal: u16] [@mode l]) max min |> not);
  Expect_test_helpers_base.require (([%equal: u16] [@mode l]) min min)
;;]

let%expect_test "to_int" =
  let test n = print_s [%sexp (U16.to_int (U16.of_int_exn n) : int)] in
  test 0;
  [%expect {| 0 |}];
  test 65535;
  [%expect {| 65535 |}]
;;

let%expect_test "of_int_exn errors" =
  let test ~(here : [%call_pos]) n =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore (U16.of_int_exn n : u16))
  in
  test (-1);
  [%expect {| (Failure "U16.of_int_exn got integer out of range: -1") |}];
  test 65536;
  [%expect {| (Failure "U16.of_int_exn got integer out of range: 65536") |}]
;;

let%expect_test "to_i64" =
  let test n = print_s [%sexp (U16.to_i64 (U16.of_int_exn n) : i64)] in
  test 0;
  [%expect {| 0 |}];
  test 1;
  [%expect {| 1 |}];
  test 32767;
  [%expect {| 32767 |}];
  test 32768;
  [%expect {| 32768 |}];
  test 65535;
  [%expect {| 65535 |}]
;;

let%expect_test "of_i64_trunc" =
  let test n = print_s [%sexp (U16.of_i64_trunc n : u16)] in
  test #0L;
  [%expect {| 0 |}];
  test #1L;
  [%expect {| 1 |}];
  test #32767L;
  [%expect {| 32767 |}];
  test #32768L;
  [%expect {| 32768 |}];
  test #65535L;
  [%expect {| 65535 |}];
  (* Truncation cases *)
  test #65536L;
  [%expect {| 0 |}];
  test #65537L;
  [%expect {| 1 |}];
  test (-#1L);
  [%expect {| 65535 |}]
;;

let%expect_test "bounds" =
  let test n = print_endline (Printf.sprintf "%016LX" (n |> U16.to_i64 |> I64.box)) in
  test U16.min_value;
  [%expect {| 0000000000000000 |}];
  test U16.max_value;
  [%expect {| 000000000000FFFF |}]
;;
