open! Base
open! Ox_kernel
open Stdio

module I8 = struct
  include I8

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

module _ : Int_intf.Signed.S [@kind bits8] = I8
module _ = Test_against_int64.Test_sign_agnostic [@kind bits8] (I8)
module _ = Test_against_int64.Test_signed [@kind bits8] (I8)
module _ = Test_against_int64.Test_conversions [@kind bits8] (I8)
module _ = Checked_operations_test.Test_signed [@kind bits8] (I8)

[%%template
[@@@alloc.default a = (heap, stack)]

let%expect_test "sexp_of" =
  let test n = print_s ([%sexp (n : i8)] [@alloc a]) [@nontail] in
  test #0s;
  [%expect {| 0 |}];
  test #127s;
  [%expect {| 127 |}];
  test (-#128s);
  [%expect {| -128 |}];
  test (-#1s);
  [%expect {| -1 |}]
;;]

let%expect_test "of_sexp" =
  let test s = print_s [%sexp ([%of_sexp: i8] (Atom s) : i8)] in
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
    test "127";
    [%expect {| 127 |}];
    test "0u127";
    [%expect {| 127 |}];
    test "0x7F";
    [%expect {| 127 |}];
    test "0o177";
    [%expect {| 127 |}];
    test "0b01111111";
    [%expect {| 127 |}]
  in
  let () =
    test "-128";
    [%expect {| -128 |}];
    test "0u128";
    [%expect {| -128 |}];
    test "0x80";
    [%expect {| -128 |}];
    test "0o200";
    [%expect {| -128 |}];
    test "0b10000000";
    [%expect {| -128 |}]
  in
  let () =
    test "-1";
    [%expect {| -1 |}];
    test "0u255";
    [%expect {| -1 |}];
    test "0xFF";
    [%expect {| -1 |}];
    test "0o377";
    [%expect {| -1 |}];
    test "0b11111111";
    [%expect {| -1 |}]
  in
  (* N.b. these are consistent with [int]. *)
  let () =
    test "1";
    [%expect {| 1 |}];
    test "-0u255";
    [%expect {| 1 |}];
    test "-0xFF";
    [%expect {| 1 |}];
    test "-0o377";
    [%expect {| 1 |}];
    test "-0b11111111";
    [%expect {| 1 |}]
  in
  ()
;;

let%expect_test "of_sexp errors" =
  let test ~(here : [%call_pos]) s =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore ([%of_sexp: i8] s : i8))
  in
  test (List []);
  [%expect {| (Of_sexp_error "i8_of_sexp: atom needed" (invalid_sexp ())) |}];
  let test ~(here : [%call_pos]) s = test ~here (Atom s) in
  test "128";
  [%expect
    {| (Of_sexp_error "i8_of_sexp: (Failure Int8.of_string)" (invalid_sexp 128)) |}];
  test "-129";
  [%expect
    {| (Of_sexp_error "i8_of_sexp: (Failure Int8.of_string)" (invalid_sexp -129)) |}];
  test "0u256";
  [%expect
    {| (Of_sexp_error "i8_of_sexp: (Failure Int8.of_string)" (invalid_sexp 0u256)) |}];
  test "0x100";
  [%expect
    {| (Of_sexp_error "i8_of_sexp: (Failure Int8.of_string)" (invalid_sexp 0x100)) |}];
  test "0o400";
  [%expect
    {| (Of_sexp_error "i8_of_sexp: (Failure Int8.of_string)" (invalid_sexp 0o400)) |}];
  test "0b100000000";
  [%expect
    {|
    (Of_sexp_error
     "i8_of_sexp: (Failure Int8.of_string)"
     (invalid_sexp 0b100000000))
    |}]
;;

[%%template
[@@@mode.default l = (global, local)]

let%expect_test "compare" =
  Expect_test_helpers_base.require (([%compare: i8] [@mode l]) #0s #0s = 0);
  Expect_test_helpers_base.require (([%compare: i8] [@mode l]) #0s #1s < 0);
  Expect_test_helpers_base.require (([%compare: i8] [@mode l]) #1s #0s > 0);
  Expect_test_helpers_base.require (([%compare: i8] [@mode l]) #1s #1s = 0)
;;

let%expect_test "equal" =
  Expect_test_helpers_base.require (([%equal: i8] [@mode l]) #0s #0s);
  Expect_test_helpers_base.require (([%equal: i8] [@mode l]) (-#1s) #0s |> not);
  Expect_test_helpers_base.require (([%equal: i8] [@mode l]) #0s (-#1s) |> not);
  Expect_test_helpers_base.require (([%equal: i8] [@mode l]) (-#1s) (-#1s))
;;]

let%expect_test "to_i64" =
  let test n = print_s [%sexp (I8.to_i64 n : i64)] in
  test #0s;
  [%expect {| 0 |}];
  test #1s;
  [%expect {| 1 |}];
  test #127s;
  [%expect {| 127 |}];
  test (-#1s);
  [%expect {| -1 |}];
  test (-#128s);
  [%expect {| -128 |}]
;;

let%expect_test "of_i64_trunc" =
  let test n = print_s [%sexp (I8.of_i64_trunc n : i8)] in
  test #0L;
  [%expect {| 0 |}];
  test #1L;
  [%expect {| 1 |}];
  test #127L;
  [%expect {| 127 |}];
  test (-#1L);
  [%expect {| -1 |}];
  test (-#128L);
  [%expect {| -128 |}];
  (* Truncation cases *)
  test #128L;
  [%expect {| -128 |}];
  test #255L;
  [%expect {| -1 |}];
  test #256L;
  [%expect {| 0 |}];
  test (-#129L);
  [%expect {| 127 |}]
;;

let%expect_test "bounds" =
  let test n = print_endline (Printf.sprintf "%016LX" (n |> I8.to_i64 |> I64.box)) in
  test I8.min_value;
  [%expect {| FFFFFFFFFFFFFF80 |}];
  test I8.max_value;
  [%expect {| 000000000000007F |}]
;;
