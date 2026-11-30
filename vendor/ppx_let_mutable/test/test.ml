open! Base
open Expect_test_helpers_base

(* [let%mutable x = e in body] binds a mutable variable. Within the body, reads are
   written [%mutable x] and writes [%mutable x := e]. Each extension point expands in
   place: to a [let mutable] binding, a variable reference, and a variable assignment when
   JS compiler extensions are available, and to a [ref] binding, [!x], and [x := e]
   otherwise. *)
let%expect_test _ =
  let%mutable x = "foo" in
  print_endline [%mutable x];
  [%expect {| foo |}];
  [%mutable x <- "bar"];
  print_endline [%mutable x];
  [%expect {| bar |}]
;;

(* [let%mutable] bindings can shadow each other; the right-hand side of the shadowing
   binding still sees the outer variable. *)
let%expect_test _ =
  let%mutable x = "foo" in
  [%mutable x <- [%mutable x] ^ "+"];
  let%mutable x = [%mutable x] ^ "bar" in
  let%mutable suffix = "" in
  [%mutable suffix <- "!"];
  [%mutable x <- [%mutable x] ^ [%mutable suffix]];
  print_endline [%mutable x];
  [%expect {| foo+bar! |}]
;;
