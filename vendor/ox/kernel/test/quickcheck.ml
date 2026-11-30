open! Base
open! Ox_kernel

(* Sanity check for int quickcheck generators. *)

let print_examples_of (module M : Base_quickcheck.Test.S) =
  let examples = ref [] in
  Base_quickcheck.Test.run_exn
    ~config:{ Base_quickcheck.Test.default_config with test_count = 20 }
    (module M)
    ~f:(fun example -> examples := M.sexp_of_t example :: !examples);
  Stdio.print_s (Sexp.List !examples)
;;

let%expect_test "i8 examples" =
  print_examples_of
    (module struct
      type t = { x : i8 } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: i8] x
    end);
  [%expect
    {| (115 -18 112 -1 -1 14 104 -91 -35 -36 1 -32 -126 -119 -33 47 123 8 -99 -47) |}]
;;

let%expect_test "u8 examples" =
  print_examples_of
    (module struct
      type t = { x : u8 } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: u8] x
    end);
  [%expect
    {| (115 238 112 255 255 14 104 165 221 220 1 224 130 137 223 47 123 8 157 209) |}]
;;

let%expect_test "i16 examples" =
  print_examples_of
    (module struct
      type t = { x : i16 } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: i16] x
    end);
  [%expect
    {|
    (115 30702 1136 -1 -1 -27890 7016 -10331 -1315 18140 1 -32 2178 -32119 -28705
     -209 -20613 -31736 -22627 11217)
    |}]
;;

let%expect_test "u16 examples" =
  print_examples_of
    (module struct
      type t = { x : u16 } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: u16] x
    end);
  [%expect
    {|
    (115 30702 1136 65535 65535 37646 7016 55205 64221 18140 1 65504 2178 33417
     36831 65327 44923 33800 42909 11217)
    |}]
;;

let%expect_test "i32 examples" =
  print_examples_of
    (module struct
      type t = { x : i32 } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: i32] x
    end);
  [%expect
    {|
    (115 6126 1136 -1 2147483647 2134798 -4 1234853 31453 18140 1 -32 -15464318
     33417 -28705 -209 11 -24 -6117475 11676625)
    |}]
;;

let%expect_test "u32 examples" =
  print_examples_of
    (module struct
      type t = { x : u32 } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: u32] x
    end);
  [%expect
    {|
    (115 6126 1136 4294967295 2147483647 2134798 4294967292 1234853 31453 18140 1
     4294967264 4279502978 33417 4294938591 4294967087 11 4294967272 4288849821
     11676625)
    |}]
;;

let%expect_test "i64 examples" =
  print_examples_of
    (module struct
      type t = { x : i64 } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: i64] x
    end);
  [%expect
    {|
    (115 21238113138670 1136 -1 9223372036854775807 2134798 -10997523608
     8499446610581413 120761852689117 18140 1 -32 -15464318 33417 -28705 -209
     34567401339 -75501435896 -22512352878221411 11676625)
    |}]
;;

let%expect_test "u64 examples" =
  print_examples_of
    (module struct
      type t = { x : u64 } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: u64] x
    end);
  [%expect
    {|
    (115 21238113138670 1136 18446744073709551615 9223372036854775807 2134798
     18446744062712028008 8499446610581413 120761852689117 18140 1
     18446744073709551584 18446744073694087298 33417 18446744073709522911
     18446744073709551407 34567401339 18446743998208115720 18424231720831330205
     11676625)
    |}]
;;

let%expect_test ("isize examples" [@tags "no-js"]) =
  print_examples_of
    (module struct
      type t = { x : isize } [@@deriving quickcheck]

      let sexp_of_t { x } = [%sexp_of: isize] x
    end);
  [%expect
    {|
    (115 21238113138670 1136 -1 9223372036854775807 2134798 -10997523608
     8499446610581413 120761852689117 18140 1 -32 -15464318 33417 -28705 -209
     34567401339 -75501435896 -22512352878221411 11676625)
    |}]
;;
