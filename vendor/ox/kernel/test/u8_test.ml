open! Base
open! Ox_kernel
open Stdio

module U8 = struct
  include U8

  let bswap x = x

  module Wrapping = struct
    include Wrapping

    let bswap x = x
  end

  module Checked = struct
    include Checked

    let bswap x = x
  end
end

module _ : Int_intf.Unsigned.S [@kind bits8] = U8
module _ = Test_against_int64.Test_sign_agnostic [@kind bits8] (U8)
module _ = Test_against_int64.Test_unsigned [@kind bits8] (U8)
module _ = Checked_operations_test.Test_unsigned [@kind bits8] (U8)

[%%template
[@@@alloc.default a = (heap, stack)]

let%expect_test "sexp_of" =
  let test n = print_s ([%sexp (n : u8)] [@alloc a]) [@nontail] in
  test U8.min_value;
  [%expect {| 0 |}];
  test U8.max_value;
  [%expect {| 255 |}]
;;]

let%expect_test "of_sexp" =
  let test s = print_s [%sexp ([%of_sexp: u8] (Atom s) : u8)] in
  let () =
    test "0";
    [%expect {| 0 |}];
    test "0u0";
    [%expect {| 0 |}];
    test "0x0";
    [%expect {| 0 |}];
    test "0o0";
    [%expect {| 0 |}];
    test "0b0";
    [%expect {| 0 |}]
  in
  let () =
    test "255";
    [%expect {| 255 |}];
    test "0u255";
    [%expect {| 255 |}];
    test "0xFF";
    [%expect {| 255 |}];
    test "0o377";
    [%expect {| 255 |}];
    test "0b11111111";
    [%expect {| 255 |}]
  in
  ()
;;

let%expect_test "of_sexp errors" =
  let test ~(here : [%call_pos]) s =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore ([%of_sexp: u8] s : u8))
  in
  test (List []);
  [%expect {| (Of_sexp_error "int64_of_sexp: atom needed" (invalid_sexp ())) |}];
  let test ~(here : [%call_pos]) s = test ~here (Atom s) in
  test "-1";
  [%expect
    {| (Of_sexp_error "U8.of_i64_exn got integer out of range: -1" (invalid_sexp -1)) |}];
  test "256";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: 256"
     (invalid_sexp 256))
    |}];
  test "0u256";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: 256"
     (invalid_sexp 0u256))
    |}];
  test "0x100";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: 256"
     (invalid_sexp 0x100))
    |}];
  test "0o400";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: 256"
     (invalid_sexp 0o400))
    |}];
  test "0b100000000";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: 256"
     (invalid_sexp 0b100000000))
    |}];
  test "-0u9223372036854775807";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: -9223372036854775807"
     (invalid_sexp -0u9223372036854775807))
    |}];
  test "-0x7FFFFFFFFFFFFFFF";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: -9223372036854775807"
     (invalid_sexp -0x7FFFFFFFFFFFFFFF))
    |}];
  test "-0o777777777777777777777";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: -9223372036854775807"
     (invalid_sexp -0o777777777777777777777))
    |}];
  test "-0b111111111111111111111111111111111111111111111111111111111111111";
  [%expect
    {|
    (Of_sexp_error
     "U8.of_i64_exn got integer out of range: -9223372036854775807"
     (invalid_sexp
      -0b111111111111111111111111111111111111111111111111111111111111111))
    |}]
;;

[%%template
[@@@mode.default l = (global, local)]

let%expect_test "compare" =
  let min = U8.min_value in
  let max = U8.max_value in
  Expect_test_helpers_base.require (([%compare: u8] [@mode l]) min min = 0);
  Expect_test_helpers_base.require (([%compare: u8] [@mode l]) min max < 0);
  Expect_test_helpers_base.require (([%compare: u8] [@mode l]) max min > 0);
  Expect_test_helpers_base.require (([%compare: u8] [@mode l]) max max = 0)
;;

let%expect_test "equal" =
  let min = U8.min_value in
  let max = U8.max_value in
  Expect_test_helpers_base.require (([%equal: u8] [@mode l]) max max);
  Expect_test_helpers_base.require (([%equal: u8] [@mode l]) min max |> not);
  Expect_test_helpers_base.require (([%equal: u8] [@mode l]) max min |> not);
  Expect_test_helpers_base.require (([%equal: u8] [@mode l]) min min)
;;]

let%expect_test "to_int" =
  let test n = print_s [%sexp (U8.to_int (U8.of_int_exn n) : int)] in
  test 0;
  [%expect {| 0 |}];
  test 255;
  [%expect {| 255 |}]
;;

let%expect_test "of_int_trunc" =
  let test n = print_s [%sexp (U8.of_int_trunc n : u8)] in
  test 0;
  [%expect {| 0 |}];
  test 255;
  [%expect {| 255 |}];
  test (-1);
  [%expect {| 255 |}];
  test 256;
  [%expect {| 0 |}]
;;

let%expect_test "of_int_exn" =
  let test n = print_s [%sexp (U8.of_int_exn n : u8)] in
  test 0;
  [%expect {| 0 |}];
  test 255;
  [%expect {| 255 |}]
;;

let%expect_test "of_int_exn errors" =
  let test ~(here : [%call_pos]) n =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore (U8.of_int_exn n : u8))
  in
  test (-1);
  [%expect {| (Failure "U8.of_int_exn got integer out of range: -1") |}];
  test 256;
  [%expect {| (Failure "U8.of_int_exn got integer out of range: 256") |}]
;;

let%expect_test "to_char" =
  let test n = print_s [%sexp (U8.to_char (U8.of_int_exn n) : char)] in
  test 0;
  [%expect {| "\000" |}];
  test 255;
  [%expect {| "\255" |}]
;;

let%expect_test "of_char" =
  let test c = print_s [%sexp (U8.of_char c : u8)] in
  test '\000';
  [%expect {| 0 |}];
  test '\255';
  [%expect {| 255 |}]
;;

let%expect_test "to_i64" =
  let test n = print_s [%sexp (U8.to_i64 (U8.of_int_exn n) : i64)] in
  test 0;
  [%expect {| 0 |}];
  test 1;
  [%expect {| 1 |}];
  test 127;
  [%expect {| 127 |}];
  test 128;
  [%expect {| 128 |}];
  test 255;
  [%expect {| 255 |}]
;;

let%expect_test "of_i64_trunc" =
  let test n = print_s [%sexp (U8.of_i64_trunc n : u8)] in
  test #0L;
  [%expect {| 0 |}];
  test #1L;
  [%expect {| 1 |}];
  test #127L;
  [%expect {| 127 |}];
  test #128L;
  [%expect {| 128 |}];
  test #255L;
  [%expect {| 255 |}];
  (* Truncation cases *)
  test #256L;
  [%expect {| 0 |}];
  test #257L;
  [%expect {| 1 |}];
  test (-#1L);
  [%expect {| 255 |}]
;;

let%expect_test "bounds" =
  let test n = print_endline (Printf.sprintf "%016LX" (n |> U8.to_i64 |> I64.box)) in
  test U8.min_value;
  [%expect {| 0000000000000000 |}];
  test U8.max_value;
  [%expect {| 00000000000000FF |}]
;;
