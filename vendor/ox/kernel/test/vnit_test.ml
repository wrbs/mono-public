open! Base
open! Ox_kernel
open Stdio

[%%template
[@@@alloc.default a = (heap, stack)]

let%expect_test "sexp_of" =
  print_s ([%sexp (Vnit.unbox () : vnit)] [@alloc a]);
  [%expect {| () |}]
;;]

let%expect_test "of_sexp" =
  print_s [%sexp ([%of_sexp: vnit] (List []) : vnit)];
  [%expect {| () |}]
;;

let%expect_test "of_sexp errors" =
  let test ~(here : [%call_pos]) s =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      Vnit.box ([%of_sexp: vnit] s))
  in
  test (Atom "");
  [%expect {| (Of_sexp_error "unit_of_sexp: empty list needed" (invalid_sexp "")) |}];
  test (List [ Atom "" ]);
  [%expect {| (Of_sexp_error "unit_of_sexp: empty list needed" (invalid_sexp (""))) |}];
  test (List [ List [] ]);
  [%expect {| (Of_sexp_error "unit_of_sexp: empty list needed" (invalid_sexp (()))) |}]
;;

[%%template
[@@@mode.default l = (global, local)]

let%expect_test "compare" =
  Expect_test_helpers_base.require
    (([%compare: vnit] [@mode l]) (Vnit.unbox ()) (Vnit.unbox ()) = 0)
;;

let%expect_test "equal" =
  Expect_test_helpers_base.require
    (([%equal: vnit] [@mode l]) (Vnit.unbox ()) (Vnit.unbox ()))
;;]
