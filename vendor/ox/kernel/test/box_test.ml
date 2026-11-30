open! Base
open! Ox_kernel
open Stdio

[%%template
[@@@kind k = ((value_or_null & bits64) & word)]
[@@@mode v = (read_write, read)]
[@@@alloc a @ l = (heap @ global, stack @ local)]

let%expect_test "roundtrip" =
  print_s
    [%sexp
      ((Box.unbox [@kind k] [@mode l v])
         ((Box.box [@kind k] [@mode v] [@alloc a]) #(#(1, #2L), #3n))
       : #(#(int * i64) * isize))];
  [%expect {| ((1 2) 3) |}]
;;]
