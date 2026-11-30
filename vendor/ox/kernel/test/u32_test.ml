open! Base
open! Ox_kernel
open Stdio

[%%template
[@@@alloc.default a = (heap, stack)]

let%expect_test "sexp_of" =
  let test n = print_s (Sexp.globalize ([%sexp (n : u32)] [@alloc a])) in
  test U32.min_value;
  [%expect {| 0 |}];
  test U32.max_value;
  [%expect {| 4294967295 |}]
;;]

let%expect_test "of_sexp" =
  let test s = print_s [%sexp ([%of_sexp: u32] (Atom s) : u32)] in
  test "0";
  [%expect {| 0 |}];
  test "4294967295";
  [%expect {| 4294967295 |}]
;;

let%expect_test "of_sexp errors" =
  let test ~(here : [%call_pos]) s =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore ([%of_sexp: u32] s : u32))
  in
  test (List []);
  [%expect {| (Of_sexp_error "int64_of_sexp: atom needed" (invalid_sexp ())) |}];
  let test ~(here : [%call_pos]) s = test ~here (Atom s) in
  test "-1";
  [%expect
    {|
    (Of_sexp_error
     "U32.of_i64_exn got integer out of range: -1"
     (invalid_sexp -1))
    |}];
  test "4294967296";
  [%expect
    {|
    (Of_sexp_error
     "U32.of_i64_exn got integer out of range: 4294967296"
     (invalid_sexp 4294967296))
    |}]
;;

[%%template
[@@@mode.default l = (global, local)]

let%expect_test "compare" =
  let min = U32.min_value in
  let max = U32.max_value in
  Expect_test_helpers_base.require (([%compare: u32] [@mode l]) min min = 0);
  Expect_test_helpers_base.require (([%compare: u32] [@mode l]) min max < 0);
  Expect_test_helpers_base.require (([%compare: u32] [@mode l]) max min > 0);
  Expect_test_helpers_base.require (([%compare: u32] [@mode l]) max max = 0)
;;

let%expect_test "equal" =
  let min = U32.min_value in
  let max = U32.max_value in
  Expect_test_helpers_base.require (([%equal: u32] [@mode l]) max max);
  Expect_test_helpers_base.require (([%equal: u32] [@mode l]) min max |> not);
  Expect_test_helpers_base.require (([%equal: u32] [@mode l]) max min |> not);
  Expect_test_helpers_base.require (([%equal: u32] [@mode l]) min min)
;;]

let%expect_test "to_int" =
  let test n =
    print_s [%sexp (U32.to_i64 (U32.of_i64_exn n) : i64)];
    print_s [%sexp (U32.to_i64 (U32.of_i64_trunc n) : i64)]
  in
  test #0L;
  [%expect
    {|
    0
    0
    |}];
  test #4294967295L;
  [%expect
    {|
    4294967295
    4294967295
    |}]
;;

let%expect_test "of_int_exn errors" =
  let test ~(here : [%call_pos]) n =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore (U32.of_i64_exn n : u32))
  in
  test (-#1L);
  [%expect {| (Failure "U32.of_i64_exn got integer out of range: -1") |}];
  test #4294967296L;
  [%expect {| (Failure "U32.of_i64_exn got integer out of range: 4294967296") |}]
;;

let%expect_test "to_i64" =
  let test n =
    print_s [%sexp (U32.to_i64 (U32.of_i64_exn n) : i64)];
    print_s [%sexp (U32.to_i64 (U32.of_i64_trunc n) : i64)]
  in
  test #0L;
  [%expect
    {|
    0
    0
    |}];
  test #4294967295L;
  [%expect
    {|
    4294967295
    4294967295
    |}]
;;

let%expect_test "of_i64_exn errors" =
  let test ~(here : [%call_pos]) n =
    Expect_test_helpers_base.require_does_raise ~here (fun () ->
      ignore (U32.of_i64_exn n : u32))
  in
  test (-#1L);
  [%expect {| (Failure "U32.of_i64_exn got integer out of range: -1") |}];
  test #4294967296L;
  [%expect {| (Failure "U32.of_i64_exn got integer out of range: 4294967296") |}]
;;

let%expect_test "bounds" =
  let test n = print_endline (Printf.sprintf "%016LX" (n |> U32.to_i64 |> I64.box)) in
  test U32.min_value;
  [%expect {| 0000000000000000 |}];
  test U32.max_value;
  [%expect {| 00000000FFFFFFFF |}]
;;

(* [int] width varies by backend (63 bits native, 32 on js_of_ocaml, 31 on wasm_of_ocaml),
   so results are checked as properties against the unsigned [i64] value rather than
   printed, except for inputs whose result is the same everywhere. *)
let%expect_test "to_int_trunc / to_int_exn" =
  let check ~(here : [%call_pos]) t =
    let i64 = I64.box (U32.to_i64 t) in
    Expect_test_helpers_base.require_equal
      ~here
      (module Int)
      (U32.to_int_trunc t)
      (Int64.to_int_trunc i64);
    let fits = Int64.(i64 <= of_int Int.max_value) in
    match Result.try_with (fun () -> U32.to_int_exn t) with
    | Ok i ->
      Expect_test_helpers_base.require ~here fits;
      Expect_test_helpers_base.require_equal ~here (module Int64) (Int64.of_int i) i64
    | Error _ -> Expect_test_helpers_base.require ~here (not fits)
  in
  check (U32.of_int_exn 0);
  check (U32.of_int_exn 1);
  (* The js/wasm boundary: fits in a 32-bit [int] (js) but not in a 31-bit one (wasm). *)
  check (U32.of_i64_exn #0x7FFF_FFFFL);
  check U32.max_value;
  let test n =
    let to_int_trunc = U32.to_int_trunc n in
    let to_int_exn = Result.try_with (fun () -> U32.to_int_exn n) in
    print_s [%message (n : u32) (to_int_trunc : int) (to_int_exn : (int, exn) Result.t)]
  in
  test (U32.of_i64_exn #0L);
  test (U32.of_i64_exn #1L);
  [%expect
    {|
    ((n 0) (to_int_trunc 0) (to_int_exn (Ok 0)))
    ((n 1) (to_int_trunc 1) (to_int_exn (Ok 1)))
    |}]
;;
