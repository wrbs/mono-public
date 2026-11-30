(* This functor (which is never called) is just to test that our
   [test-functors-are-running.t] behaves as advertised *)
module _ () = struct
  let%expect_test "DO NOT PRINT" = assert false
end
