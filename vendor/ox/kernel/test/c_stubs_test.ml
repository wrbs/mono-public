open! Base
open! Ox_kernel
open Stdio

external slice_len
  : ('a : any).
  ('a Slice.t[@unpacked]) -> isize
  = "caml_no_bytecode_impl" "ox_slice_len"

let%expect_test ("test stubs" [@tags "no-js"]) =
  let slice = Slice.of_array [| 1; 2; 3 |] in
  print_s [%sexp (slice_len slice : isize)];
  [%expect {| 3 |}]
;;
