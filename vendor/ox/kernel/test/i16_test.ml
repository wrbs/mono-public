open! Base
open! Ox_kernel
open Stdio
module _ : Int_intf.Signed.S [@kind bits16] = I16
module _ = Test_against_int64.Test_sign_agnostic [@kind bits16] (I16)
module _ = Test_against_int64.Test_signed [@kind bits16] (I16)
module _ = Test_against_int64.Test_conversions [@kind bits16] (I16)
module _ = Checked_operations_test.Test_signed [@kind bits16] (I16)

[%%template
[@@@alloc.default a = (heap, stack)]

let%expect_test "sexp_of" =
  let test n = print_s ([%sexp (n : i16)] [@alloc a]) [@nontail] in
  test #0S;
  [%expect {| 0 |}];
  test #32767S;
  [%expect {| 32767 |}];
  test (-#32768S);
  [%expect {| -32768 |}];
  test (-#1S);
  [%expect {| -1 |}]
;;]

let%expect_test "of_sexp" =
  let test s = print_s [%sexp ([%of_sexp: i16] (Atom s) : i16)] in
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
    test "32767";
    [%expect {| 32767 |}];
    test "0u32767";
    [%expect {| 32767 |}];
    test "0x7FFF";
    [%expect {| 32767 |}];
    test "0o077777";
    [%expect {| 32767 |}];
    test "0b0111111111111111";
    [%expect {| 32767 |}]
  in
  let () =
    test "-32768";
    [%expect {| -32768 |}];
    test "0u32768";
    [%expect {| -32768 |}];
    test "0x8000";
    [%expect {| -32768 |}];
    test "0o100000";
    [%expect {| -32768 |}];
    test "0b1000000000000000";
    [%expect {| -32768 |}]
  in
  let () =
    test "-1";
    [%expect {| -1 |}];
    test "0u65535";
    [%expect {| -1 |}];
    test "0xFFFF";
    [%expect {| -1 |}];
    test "0o177777";
    [%expect {| -1 |}];
    test "0b1111111111111111";
    [%expect {| -1 |}]
  in
  (* N.b. these are consistent with [int]. *)
  let () =
    test "1";
    [%expect {| 1 |}];
    test "-0u65535";
    [%expect {| 1 |}];
    test "-0xFFFF";
    [%expect {| 1 |}];
    test "-0o177777";
    [%expect {| 1 |}];
    test "-0b1111111111111111";
    [%expect {| 1 |}]
  in
  ()
;;

let%expect_test "of_sexp errors" =
  let test ~(here : [%call_pos]) s =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore ([%of_sexp: i16] s : i16))
  in
  test (List []);
  [%expect {| (Of_sexp_error "i16_of_sexp: atom needed" (invalid_sexp ())) |}];
  let test ~(here : [%call_pos]) s = test ~here (Atom s) in
  test "32768";
  [%expect
    {| (Of_sexp_error "i16_of_sexp: (Failure Int16.of_string)" (invalid_sexp 32768)) |}];
  test "-32769";
  [%expect
    {| (Of_sexp_error "i16_of_sexp: (Failure Int16.of_string)" (invalid_sexp -32769)) |}];
  test "0u65536";
  [%expect
    {|
    (Of_sexp_error
     "i16_of_sexp: (Failure Int16.of_string)"
     (invalid_sexp 0u65536))
    |}];
  test "0x10000";
  [%expect
    {|
    (Of_sexp_error
     "i16_of_sexp: (Failure Int16.of_string)"
     (invalid_sexp 0x10000))
    |}];
  test "0o200000";
  [%expect
    {|
    (Of_sexp_error
     "i16_of_sexp: (Failure Int16.of_string)"
     (invalid_sexp 0o200000))
    |}];
  test "0b10000000000000000";
  [%expect
    {|
    (Of_sexp_error
     "i16_of_sexp: (Failure Int16.of_string)"
     (invalid_sexp 0b10000000000000000))
    |}]
;;

[%%template
[@@@mode.default l = (global, local)]

let%expect_test "compare" =
  Expect_test_helpers_base.require (([%compare: i16] [@mode l]) #0S #0S = 0);
  Expect_test_helpers_base.require (([%compare: i16] [@mode l]) (-#1S) #0S < 0);
  Expect_test_helpers_base.require (([%compare: i16] [@mode l]) #0S (-#1S) > 0);
  Expect_test_helpers_base.require (([%compare: i16] [@mode l]) (-#1S) (-#1S) = 0)
;;

let%expect_test "equal" =
  Expect_test_helpers_base.require (([%equal: i16] [@mode l]) #0S #0S);
  Expect_test_helpers_base.require (([%equal: i16] [@mode l]) #0S #1S |> not);
  Expect_test_helpers_base.require (([%equal: i16] [@mode l]) #1S #0S |> not);
  Expect_test_helpers_base.require (([%equal: i16] [@mode l]) #1S #1S)
;;]

let%expect_test "bounds" =
  let test n = print_endline (Printf.sprintf "%016LX" (n |> I16.to_i64 |> I64.box)) in
  test I16.min_value;
  [%expect {| FFFFFFFFFFFF8000 |}];
  test I16.max_value;
  [%expect {| 0000000000007FFF |}]
;;
