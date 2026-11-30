open! Base
open! Ox_kernel
open! Unboxed_datatypes
open Stdio

[%%template
[@@@kind_set.define tested_kinds = (value_or_null, base_non_value)]

(* Extend [Slice] with a version of [empty] that abstracts over whether [empty] is
   currently available (always available for generic [slice]s and available on native only
   for external [slice]s) *)
module type%template
  [@kind k = (value_or_null & bits64, bits64)] [@mode v = (read_write, immutable)]
  Slice = sig
  include Ox_kernel.Slice.S [@kind k] [@mode v]

  val empty : ('a : any). unit -> 'a t [@@zero_alloc]
end

let sexp_of_char_u c = c |> Stdlib_stable.Char_u.to_char |> [%sexp_of: char]

module%template
  [@kind k = (value_or_null & bits64, bits64)]
  Test
    (Ptr : sig
       include
         Ox_kernel.Ptr.S
         [@kind k] [@mode read_write]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t

       module Imm : sig
         include
           Ox_kernel.Ptr.S
           [@kind k] [@mode immutable]
           with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t

         (* External and generic ptrs expose that they use different [[@@layout_poly]]
            [unsafe_get] primitives, so to abstract over the two we accept kind-templated
            bindings instead. *)
         [%%template:
         [@@@kind.default kp = tested_kinds]
         [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

         val unsafe_get : ('a : kp). 'a t @ l v -> 'a @ l v @@ portable [@@zero_alloc]]
       end

       include
         Ox_kernel.Ptr.Mut
         with type ('a : any) imm := 'a Imm.t
          and type ('a : any) t := 'a t

       [%%template:
       [@@@kind.default kp = tested_kinds]
       [@@@mode.default l = (global, local), v = (read_write, read)]

       val unsafe_get : ('a : kp). 'a t @ l v -> 'a @ l v @@ portable [@@zero_alloc]]
     end)
    (Addr : sig
       include
         Ox_kernel.Addr.S
         [@kind k] [@mode read_write]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
          and type ('a : any) ptr := 'a Ptr.t

       module Imm : sig
         include
           Ox_kernel.Addr.S
           [@kind k] [@mode immutable]
           with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t
            and type ('a : any) ptr := 'a Ptr.Imm.t

         (* External and generic addrs expose that they use different [[@@layout_poly]]
            [get] primitives, so to abstract over the two we accept kind-templated
            bindings instead. *)
         [%%template:
         [@@@kind.default kp = tested_kinds]
         [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

         val get : ('a : kp). 'a t @ l v -> 'a @ l v @@ portable [@@zero_alloc]]
       end

       include
         Ox_kernel.Addr.Mut
         with type ('a : any) imm := 'a Imm.t
          and type ('a : any) t := 'a t

       [%%template:
       [@@@kind.default kp = tested_kinds]
       [@@@mode.default l = (global, local), v = (read_write, read)]

       val get : ('a : kp). 'a t @ l v -> 'a @ l v @@ portable [@@zero_alloc]]
     end)
    (Slice : sig
       include
         Slice
         [@kind k] [@mode read_write]
         with type ('a : any) ptr := 'a Ptr.t
          and type ('a : any) addr := 'a Addr.t

       module Imm :
         Slice
         [@kind k] [@mode immutable]
         with type ('a : any) ptr := 'a Ptr.Imm.t
          and type ('a : any) addr := 'a Addr.Imm.t

       include
         Ox_kernel.Slice.Mut
         with type ('a : any) imm := 'a Imm.t
          and type ('a : any) t := 'a t
     end)
    (Alloc : Alloc.S_with_imm
             with type ('a : any) t := 'a Slice.t
              and type ('a : any) Imm.t := 'a Slice.Imm.t) =
struct
  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let%expect_test "of_addr" =
    let%with slice = (Alloc.with_array [@alloc a]) [: 'A' :] in
    let addr = slice |> (Slice.ptr [@mode l]) |> Addr.unsafe_of_ptr in
    let slice = (Slice.of_addr [@mode l]) addr in
    print_s [%sexp (Slice.length slice : i64)];
    [%expect {| 1 |}];
    print_s [%sexp (Slice.is_empty slice : bool)];
    [%expect {| false |}];
    print_s [%sexp ((Addr.get [@mode l]) ((Slice.addr_at [@mode l]) slice #0L) : char)];
    [%expect {| A |}];
    print_s [%sexp ((Slice.get [@mode l]) slice #0L : char)];
    [%expect {| A |}]
  ;;

  let%expect_test "unsafe_of_ptr" =
    let%with slice = (Alloc.with_array [@alloc a]) [: 'B' :] in
    let ptr = (Slice.ptr [@mode l]) slice in
    let slice = (Slice.unsafe_of_ptr [@mode l]) ptr ~len:#1L in
    print_s [%sexp (Slice.length slice : i64)];
    [%expect {| 1 |}];
    print_s [%sexp (Slice.is_empty slice : bool)];
    [%expect {| false |}];
    print_s [%sexp ((Ptr.unsafe_get [@mode l]) ((Slice.ptr [@mode l]) slice) : char)];
    [%expect {| B |}];
    print_s [%sexp ((Slice.get [@mode l]) slice #0L : char)];
    [%expect {| B |}]
  ;;

  let%expect_test "of_imm" =
    let%with slice =
      (Alloc.Imm.with_array [@kind bits8] [@alloc a]) [: #'a'; #'b'; #'c' :]
    in
    let slice = (Slice.of_imm [@mode l]) slice in
    print_s
      [%sexp
        [ ((Slice.get [@kind bits8] [@mode l read]) slice #0L : char#)
        ; ((Slice.get [@kind bits8] [@mode l read]) slice #1L : char#)
        ; ((Slice.get [@kind bits8] [@mode l read]) slice #2L : char#)
        ]];
    [%expect {| (a b c) |}]
  ;;

  let%expect_test "sub" =
    let%with slice =
      (Alloc.with_array [@kind bits8] [@alloc a]) [: #'\x1F'; #'\x2F'; #'\x4F'; #'\x8F' :]
    in
    print_s [%sexp (Slice.length slice : i64)];
    [%expect {| 4 |}];
    print_s
      [%sexp
        [ ((Slice.get [@kind bits8] [@mode l]) slice #0L : char#)
        ; ((Slice.get [@kind bits8] [@mode l]) slice #1L : char#)
        ; ((Slice.get [@kind bits8] [@mode l]) slice #2L : char#)
        ; ((Slice.get [@kind bits8] [@mode l]) slice #3L : char#)
        ]];
    [%expect {| ("\031" / O "\143") |}];
    let () =
      let prefix = (Slice.sub [@kind bits8] [@mode l]) slice ~pos:#0L ~len:#1L in
      print_s [%sexp (Slice.length prefix : i64)];
      [%expect {| 1 |}];
      print_s [%sexp [ ((Slice.get [@kind bits8] [@mode l]) prefix #0L : char#) ]];
      [%expect {| ("\031") |}];
      (Slice.set [@kind bits8]) prefix #0L #'\xE0';
      print_s
        [%sexp
          [ ((Slice.get [@kind bits8] [@mode l]) slice #0L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #1L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #2L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #3L : char#)
          ]];
      [%expect {| ("\224" / O "\143") |}]
    in
    let () =
      let middle = (Slice.sub [@kind bits8] [@mode l]) slice ~pos:#1L ~len:#2L in
      print_s [%sexp (Slice.length middle : i64)];
      [%expect {| 2 |}];
      print_s
        [%sexp
          [ ((Slice.get [@kind bits8] [@mode l]) middle #0L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) middle #1L : char#)
          ]];
      [%expect {| (/ O) |}];
      (Slice.set [@kind bits8]) middle #0L #'\xD0';
      (Slice.set [@kind bits8]) middle #1L #'\xB0';
      print_s
        [%sexp
          [ ((Slice.get [@kind bits8] [@mode l]) slice #0L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #1L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #2L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #3L : char#)
          ]];
      [%expect {| ("\224" "\208" "\176" "\143") |}]
    in
    let () =
      let suffix = (Slice.sub [@kind bits8] [@mode l]) slice ~pos:#3L ~len:#1L in
      print_s [%sexp (Slice.length suffix : i64)];
      [%expect {| 1 |}];
      print_s [%sexp [ ((Slice.get [@kind bits8] [@mode l]) suffix #0L : char#) ]];
      [%expect {| ("\143") |}];
      (Slice.set [@kind bits8]) suffix #0L #'\x70';
      print_s
        [%sexp
          [ ((Slice.get [@kind bits8] [@mode l]) slice #0L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #1L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #2L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #3L : char#)
          ]];
      [%expect {| ("\224" "\208" "\176" p) |}]
    in
    let () =
      let whole = (Slice.sub [@kind bits8] [@mode l]) slice ~pos:#0L ~len:#4L in
      print_s [%sexp (Slice.length whole : i64)];
      [%expect {| 4 |}];
      print_s
        [%sexp
          [ ((Slice.get [@kind bits8] [@mode l]) whole #0L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) whole #1L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) whole #2L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) whole #3L : char#)
          ]];
      [%expect {| ("\224" "\208" "\176" p) |}];
      (Slice.set [@kind bits8]) whole #0L #'\x1F';
      (Slice.set [@kind bits8]) whole #1L #'\x2F';
      (Slice.set [@kind bits8]) whole #2L #'\x4F';
      (Slice.set [@kind bits8]) whole #3L #'\x8F';
      print_s
        [%sexp
          [ ((Slice.get [@kind bits8] [@mode l]) slice #0L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #1L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #2L : char#)
          ; ((Slice.get [@kind bits8] [@mode l]) slice #3L : char#)
          ]];
      [%expect {| ("\031" / O "\143") |}]
    in
    let () =
      let empty = (Slice.sub [@kind bits8] [@mode l]) slice ~pos:#2L ~len:#0L in
      print_s [%sexp (Slice.length empty : i64)];
      [%expect {| 0 |}]
    in
    ()
  ;;]

  module%test _ = struct
    let n = Native_witness_kernel.am_on_native_exn #()

    let[@kind k = (bits8, bits16, bits32, bits64, float32, float64, word)] test_bigarray1
      (type (a : k mod external64 global) b boxed)
      ~(boxed_of_int : int -> boxed)
      ~(sexp_of_boxed : [%sexp_of: boxed])
      (kind : (a, b) Ox_kernel.Slice.Bigarray_kind.t)
      (boxed_kind : (boxed, b) Bigarray.kind)
      ~f
      =
      let arr = Bigarray.Array1.init boxed_kind C_layout 5 boxed_of_int in
      (let%with.tilde slice = Slice.with_bigarray1 n kind arr in
       for%loop i = #0L to (Slice.length slice [@exclusive]) do
         (Slice.get [@kind k] [@mode local]) slice i |> f |> (Slice.set [@kind k]) slice i
       done);
      let arr = Array.init (Bigarray.Array1.dim arr) ~f:(fun idx -> arr.{idx}) in
      print_s [%sexp (arr : boxed array)]
    ;;

    let%expect_test "with_bigarray1 @bits8" =
      (test_bigarray1 [@kind bits8])
        ~boxed_of_int:Int.of_int
        ~sexp_of_boxed:[%sexp_of: int]
        I8
        Int8_signed
        ~f:I8.Wrapping.succ;
      [%expect {| (1 2 3 4 5) |}]
    ;;

    let%expect_test "with_bigarray1 @bits16" =
      (test_bigarray1 [@kind bits16])
        ~boxed_of_int:Int.of_int
        ~sexp_of_boxed:[%sexp_of: int]
        I16
        Int16_signed
        ~f:I16.Wrapping.succ;
      [%expect {| (1 2 3 4 5) |}]
    ;;

    let%expect_test "with_bigarray1 @bits32" =
      (test_bigarray1 [@kind bits32])
        ~boxed_of_int:Int32.of_int_exn
        ~sexp_of_boxed:[%sexp_of: int32]
        I32
        Int32
        ~f:I32.succ;
      [%expect {| (1 2 3 4 5) |}]
    ;;

    let%expect_test "with_bigarray1 @bits64" =
      (test_bigarray1 [@kind bits64])
        ~boxed_of_int:Int64.of_int
        ~sexp_of_boxed:[%sexp_of: int64]
        I64
        Int64
        ~f:I64.succ;
      [%expect {| (1 2 3 4 5) |}]
    ;;

    let%expect_test "with_bigarray1 @float32" =
      (test_bigarray1 [@kind float32])
        ~boxed_of_int:Float.of_int
        ~sexp_of_boxed:[%sexp_of: float]
        F32
        Float32
        ~f:(fun f -> F32.(f + one));
      [%expect {| (1 2 3 4 5) |}]
    ;;

    let%expect_test "with_bigarray1 @float64" =
      (test_bigarray1 [@kind float64])
        ~boxed_of_int:Float.of_int
        ~sexp_of_boxed:[%sexp_of: float]
        F64
        Float64
        ~f:(fun f -> F64.(f + one));
      [%expect {| (1 2 3 4 5) |}]
    ;;

    let%expect_test "with_bigarray1 @word" =
      (test_bigarray1 [@kind word])
        ~boxed_of_int:Nativeint.of_int_exn
        ~sexp_of_boxed:[%sexp_of: nativeint]
        Isize
        Nativeint
        ~f:Isize.succ;
      [%expect {| (1 2 3 4 5) |}]
    ;;
  end
  [@@tags "no-js"]

  let%expect_test "empty slice is empty" =
    let slice = Slice.empty () in
    print_s [%sexp (Slice.length slice : i64)];
    [%expect {| 0 |}];
    print_s [%sexp (Slice.is_empty slice : bool)];
    [%expect {| true |}]
  ;;

  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]
  [@@@mode v = (read_write, read)]

  let%expect_test "addr_at raises if the slice is empty" =
    let%with slice = (Alloc.with_array [@alloc a]) [::] in
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () -> ignore ((Slice.addr_at [@mode l v]) slice #0L : int Addr.t));
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      ignore ((Slice.ptr [@mode l v]) slice : int Ptr.t));
    [%expect {| |}]
  ;;

  let%expect_test "sub raises if pos and len are out-of-bounds" =
    let%with slice = (Alloc.with_array [@alloc a]) [: (); (); () :] in
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () ->
         ignore ((Slice.sub [@mode l v]) slice ~pos:(-#1L) ~len:#0L : unit Slice.t));
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      ignore ((Slice.unsafe_sub [@mode l v]) slice ~pos:(-#1L) ~len:#0L : unit Slice.t));
    [%expect {| |}];
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () -> ignore ((Slice.sub [@mode l v]) slice ~pos:#3L ~len:#0L : unit Slice.t));
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      ignore ((Slice.unsafe_sub [@mode l v]) slice ~pos:#3L ~len:#0L : unit Slice.t));
    [%expect {| |}];
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () ->
         ignore ((Slice.sub [@mode l v]) slice ~pos:#0L ~len:(-#1L) : unit Slice.t));
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      ignore ((Slice.unsafe_sub [@mode l v]) slice ~pos:#0L ~len:(-#1L) : unit Slice.t));
    [%expect {| |}];
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () -> ignore ((Slice.sub [@mode l v]) slice ~pos:#1L ~len:#3L : unit Slice.t));
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      ignore ((Slice.unsafe_sub [@mode l v]) slice ~pos:#1L ~len:#3L : unit Slice.t));
    [%expect {| |}]
  ;;

  let%expect_test "get raises if i is out of bounds" =
    let%with slice = (Alloc.with_array [@alloc a]) [: 0; 1; 2; 3; 4 :] in
    let slice = (Slice.sub [@mode l]) slice ~pos:#1L ~len:#3L in
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () -> (Slice.get [@mode l v]) slice (-#1L) [@nontail]);
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      printf "%d\n" ((Slice.unsafe_get [@mode l v]) slice (-#1L)));
    [%expect {| 0 |}];
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () -> (Slice.get [@mode l v]) slice #3L [@nontail]);
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      printf "%d\n" ((Slice.unsafe_get [@mode l v]) slice #3L));
    [%expect {| 4 |}]
  ;;]

  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let%expect_test "set raises if i is out of bounds" =
    let%with orig_slice = (Alloc.with_array [@alloc a]) [: 0; 1; 2; 3; 4 :] in
    let slice = (Slice.sub [@mode l]) orig_slice ~pos:#1L ~len:#3L in
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () -> Slice.set slice (-#1L) 666);
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      Slice.unsafe_set slice (-#1L) 999);
    [%expect {| |}];
    Expect_test_helpers_base.require_does_raise
      ~hide_positions:true
      ~here:[%here]
      (fun () -> Slice.set slice #3L 666);
    [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
    Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
      Slice.unsafe_set slice #3L 999);
    [%expect {| |}];
    print_s
      [%sexp
        ([| (Slice.get [@mode l]) orig_slice #0L
          ; (Slice.get [@mode l]) orig_slice #1L
          ; (Slice.get [@mode l]) orig_slice #2L
          ; (Slice.get [@mode l]) orig_slice #3L
          ; (Slice.get [@mode l]) orig_slice #4L
         |]
         : int array)];
    [%expect {| (999 1 2 3 999) |}]
  ;;

  let%expect_test "split_first on empty slice" =
    let%with slice = (Alloc.with_array [@alloc a]) [::] in
    let result = (Slice.split_first [@mode l]) slice in
    print_s [%sexp ((Option_u.is_none [@kind (_ : (_ : k & (k & word)))]) result : bool)];
    [%expect {| true |}]
  ;;

  let%expect_test "split_first on single-element slice" =
    let%with slice = (Alloc.with_array [@alloc a]) [: 42 :] in
    let result = (Slice.split_first [@mode l]) slice in
    print_s [%sexp ((Option_u.is_some [@kind (_ : (_ : k & (k & word)))]) result : bool)];
    [%expect {| true |}];
    match result with
    | T #(None, _) -> assert false
    | T #(Some, #(x, xs)) ->
      let x = (Addr.get [@mode l]) x in
      print_s [%sexp (x : int)];
      [%expect {| 42 |}];
      print_s [%sexp (Slice.length xs : i64)];
      [%expect {| 0 |}];
      print_s [%sexp (Slice.is_empty xs : bool)];
      [%expect {| true |}]
  ;;

  let%expect_test "split_first on multi-element slice" =
    let%with slice = (Alloc.with_array [@alloc a]) [: 1; 2; 3 :] in
    let result = (Slice.split_first [@mode l]) slice in
    print_s [%sexp ((Option_u.is_some [@kind (_ : (_ : k & (k & word)))]) result : bool)];
    [%expect {| true |}];
    match result with
    | T #(None, _) -> assert false
    | T #(Some, #(x, xs)) ->
      let x = (Addr.get [@mode l]) x in
      print_s [%sexp (x : int)];
      [%expect {| 1 |}];
      print_s [%sexp (Slice.length xs : i64)];
      [%expect {| 2 |}];
      print_s
        [%sexp
          [ ((Slice.get [@mode l]) xs #0L : int); ((Slice.get [@mode l]) xs #1L : int) ]];
      [%expect {| (2 3) |}]
  ;;

  let%expect_test "compare" =
    let%with a = (Alloc.with_array [@alloc a]) [: 1; 2; 3 :] in
    (let%with b = (Alloc.with_array [@alloc a]) [: 3; 2; 1 :] in
     (let%with c = (Alloc.with_array [@alloc a]) [: 1; 2; 3 :] in
      Expect_test_helpers_base.require (([%compare: int Slice.t] [@mode l]) a a = 0);
      Expect_test_helpers_base.require (([%compare: int Slice.t] [@mode l]) a c = 0);
      Expect_test_helpers_base.require (([%compare: int Slice.t] [@mode l]) c a = 0);
      Expect_test_helpers_base.require (([%compare: int Slice.t] [@mode l]) a b < 0);
      Expect_test_helpers_base.require (([%compare: int Slice.t] [@mode l]) b c > 0))
     [@nontail])
    [@nontail]
  ;;

  let%expect_test "equal" =
    let%with a = (Alloc.with_array [@alloc a]) [: 4; 5; 6 :] in
    (let%with b = (Alloc.with_array [@alloc a]) [: 6; 5; 4 :] in
     (let%with c = (Alloc.with_array [@alloc a]) [: 4; 5; 6 :] in
      Expect_test_helpers_base.require (([%equal: int Slice.t] [@mode l]) a a);
      Expect_test_helpers_base.require (([%equal: int Slice.t] [@mode l]) a c);
      Expect_test_helpers_base.require (([%equal: int Slice.t] [@mode l]) c a);
      Expect_test_helpers_base.require (([%equal: int Slice.t] [@mode l]) a b |> not);
      Expect_test_helpers_base.require (([%equal: int Slice.t] [@mode l]) b c |> not))
     [@nontail])
    [@nontail]
  ;;]

  [%%template
  [@@@alloc.default a @ l = (heap @ global, stack @ local)]

  let%expect_test "sexp_of" =
    let%with slice = (Alloc.with_array [@alloc a]) [: 7; 8; 9 :] in
    print_s ([%sexp (slice : int Slice.t)] [@alloc a]);
    [%expect {| (7 8 9) |}]
  ;;

  let%expect_test "single-element array (special-case on bytecode)" =
    let%with slice = (Alloc.with_array [@kind word] [@alloc a]) [: #5n :] in
    slice
    |> (Slice.sexp_of_t [@kind word] [@alloc a]) (fun i ->
      (Isize.sexp_of_t [@alloc a]) i [@exclave_if_stack a])
    |> print_s;
    [%expect {| (5) |}]
  ;;]

  module%test Imm = struct
    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read, write, immutable)]

    let%expect_test "of_addr" =
      let%with slice = (Alloc.Imm.with_array [@alloc a]) [: 'A' :] in
      let addr = slice |> (Slice.Imm.ptr [@mode l]) |> Addr.Imm.unsafe_of_ptr in
      let slice = (Slice.Imm.of_addr [@mode l v]) addr in
      print_s [%sexp (Slice.Imm.length slice : i64)];
      [%expect {| 1 |}];
      print_s [%sexp (Slice.Imm.is_empty slice : bool)];
      [%expect {| false |}];
      print_s
        [%sexp
          ((Addr.Imm.get [@mode l v]) ((Slice.Imm.addr_at [@mode l v]) slice #0L) : char)];
      [%expect {| A |}]
    ;;

    let%expect_test "unsafe_of_ptr" =
      let%with slice = (Alloc.Imm.with_array [@alloc a]) [: 'B' :] in
      let ptr = (Slice.Imm.ptr [@mode l v]) slice in
      let slice = (Slice.Imm.unsafe_of_ptr [@mode l v]) ptr ~len:#1L in
      print_s [%sexp (Slice.Imm.length slice : i64)];
      [%expect {| 1 |}];
      print_s [%sexp (Slice.Imm.is_empty slice : bool)];
      [%expect {| false |}];
      print_s
        [%sexp
          ((Ptr.Imm.unsafe_get [@mode l v]) ((Slice.Imm.ptr [@mode l v]) slice) : char)];
      [%expect {| B |}]
    ;;

    let%expect_test "sub" =
      let%with slice =
        (Alloc.Imm.with_array [@kind bits8] [@alloc a])
          [: #'\x1F'; #'\x2F'; #'\x4F'; #'\x8F' :]
      in
      print_s [%sexp (Slice.Imm.length slice : i64)];
      [%expect {| 4 |}];
      print_s
        [%sexp
          [ ((Slice.Imm.get [@kind bits8] [@mode l v]) slice #0L : char#)
          ; ((Slice.Imm.get [@kind bits8] [@mode l v]) slice #1L : char#)
          ; ((Slice.Imm.get [@kind bits8] [@mode l v]) slice #2L : char#)
          ; ((Slice.Imm.get [@kind bits8] [@mode l v]) slice #3L : char#)
          ]];
      [%expect {| ("\031" / O "\143") |}];
      let () =
        let prefix = (Slice.Imm.sub [@kind bits8] [@mode l v]) slice ~pos:#0L ~len:#1L in
        print_s [%sexp (Slice.Imm.length prefix : i64)];
        [%expect {| 1 |}];
        print_s [%sexp [ ((Slice.Imm.get [@kind bits8] [@mode l v]) prefix #0L : char#) ]];
        [%expect {| ("\031") |}]
      in
      let () =
        let middle = (Slice.Imm.sub [@kind bits8] [@mode l v]) slice ~pos:#1L ~len:#2L in
        print_s [%sexp (Slice.Imm.length middle : i64)];
        [%expect {| 2 |}];
        print_s
          [%sexp
            [ ((Slice.Imm.get [@kind bits8] [@mode l v]) middle #0L : char#)
            ; ((Slice.Imm.get [@kind bits8] [@mode l v]) middle #1L : char#)
            ]];
        [%expect {| (/ O) |}]
      in
      let () =
        let suffix = (Slice.Imm.sub [@kind bits8] [@mode l v]) slice ~pos:#3L ~len:#1L in
        print_s [%sexp (Slice.Imm.length suffix : i64)];
        [%expect {| 1 |}];
        print_s [%sexp [ ((Slice.Imm.get [@kind bits8] [@mode l v]) suffix #0L : char#) ]];
        [%expect {| ("\143") |}]
      in
      let () =
        let whole = (Slice.Imm.sub [@kind bits8] [@mode l v]) slice ~pos:#0L ~len:#4L in
        print_s [%sexp (Slice.Imm.length whole : i64)];
        [%expect {| 4 |}];
        print_s
          [%sexp
            [ ((Slice.Imm.get [@kind bits8] [@mode l v]) whole #0L : char#)
            ; ((Slice.Imm.get [@kind bits8] [@mode l v]) whole #1L : char#)
            ; ((Slice.Imm.get [@kind bits8] [@mode l v]) whole #2L : char#)
            ; ((Slice.Imm.get [@kind bits8] [@mode l v]) whole #3L : char#)
            ]];
        [%expect {| ("\031" / O "\143") |}]
      in
      let () =
        let empty = (Slice.Imm.sub [@kind bits8] [@mode l v]) slice ~pos:#2L ~len:#0L in
        print_s [%sexp (Slice.Imm.length empty : i64)];
        [%expect {| 0 |}]
      in
      ()
    ;;

    let%expect_test "split_first on empty slice" =
      let%with slice = (Alloc.Imm.with_array [@alloc a]) [::] in
      let result = (Slice.Imm.split_first [@mode l v]) slice in
      print_s
        [%sexp ((Option_u.is_none [@kind (_ : (_ : k & (k & word)))]) result : bool)];
      [%expect {| true |}]
    ;;

    let%expect_test "split_first on single-element slice" =
      let%with slice = (Alloc.Imm.with_array [@kind] [@alloc a]) [: 42 :] in
      let result = (Slice.Imm.split_first [@kind] [@mode l v]) slice in
      print_s
        [%sexp ((Option_u.is_some [@kind (_ : (_ : k & (k & word)))]) result : bool)];
      [%expect {| true |}];
      match result with
      | T #(None, _) -> assert false
      | T #(Some, #(x, xs)) ->
        let x = (Addr.Imm.get [@mode l v]) x in
        print_s [%sexp (x : int)];
        [%expect {| 42 |}];
        print_s [%sexp (Slice.Imm.length xs : i64)];
        [%expect {| 0 |}];
        print_s [%sexp (Slice.Imm.is_empty xs : bool)];
        [%expect {| true |}]
    ;;

    let%expect_test "split_first on multi-element slice" =
      let%with slice = (Alloc.Imm.with_array [@alloc a]) [: 1; 2; 3 :] in
      let result = (Slice.Imm.split_first [@mode l v]) slice in
      print_s
        [%sexp ((Option_u.is_some [@kind (_ : (_ : k & (k & word)))]) result : bool)];
      [%expect {| true |}];
      match result with
      | T #(None, _) -> ()
      | T #(Some, #(x, xs)) ->
        let x = (Addr.Imm.get [@mode l v]) x in
        print_s [%sexp (x : int)];
        [%expect {| 1 |}];
        print_s [%sexp (Slice.Imm.length xs : i64)];
        [%expect {| 2 |}];
        print_s
          [%sexp
            [ ((Slice.Imm.get [@mode l v]) xs #0L : int)
            ; ((Slice.Imm.get [@mode l v]) xs #1L : int)
            ]];
        [%expect {| (2 3) |}]
    ;;]

    let%expect_test "empty slice is empty" =
      let slice = Slice.Imm.empty () in
      print_s [%sexp (Slice.Imm.length slice : i64)];
      [%expect {| 0 |}];
      print_s [%sexp (Slice.Imm.is_empty slice : bool)];
      [%expect {| true |}]
    ;;

    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read, write, immutable)]

    let%expect_test "addr_at raises if the slice is empty" =
      let%with slice = (Alloc.Imm.with_array [@kind bits8] [@alloc a]) [::] in
      Expect_test_helpers_base.require_does_raise
        ~hide_positions:true
        ~here:[%here]
        (fun () ->
           ignore
             ((Slice.Imm.addr_at [@kind bits8] [@mode l v]) slice #0L : u8 Addr.Imm.t));
      [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
      Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
        ignore ((Slice.Imm.ptr [@mode l v]) slice : u8 Ptr.Imm.t));
      [%expect {| |}]
    ;;

    let%expect_test "sub raises if pos and len are out-of-bounds" =
      let%with slice = (Alloc.Imm.with_array [@alloc a]) [: (); (); () :] in
      Expect_test_helpers_base.require_does_raise
        ~hide_positions:true
        ~here:[%here]
        (fun () ->
           ignore
             ((Slice.Imm.sub [@mode l v]) slice ~pos:(-#1L) ~len:#0L : unit Slice.Imm.t));
      [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
      Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
        ignore
          ((Slice.Imm.unsafe_sub [@mode l v]) slice ~pos:(-#1L) ~len:#0L
           : unit Slice.Imm.t));
      [%expect {| |}];
      Expect_test_helpers_base.require_does_raise
        ~hide_positions:true
        ~here:[%here]
        (fun () ->
           ignore ((Slice.Imm.sub [@mode l v]) slice ~pos:#3L ~len:#0L : unit Slice.Imm.t));
      [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
      Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
        ignore
          ((Slice.Imm.unsafe_sub [@mode l v]) slice ~pos:#3L ~len:#0L : unit Slice.Imm.t));
      [%expect {| |}];
      Expect_test_helpers_base.require_does_raise
        ~hide_positions:true
        ~here:[%here]
        (fun () ->
           ignore
             ((Slice.Imm.sub [@mode l v]) slice ~pos:#0L ~len:(-#1L) : unit Slice.Imm.t));
      [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
      Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
        ignore
          ((Slice.Imm.unsafe_sub [@mode l v]) slice ~pos:#0L ~len:(-#1L)
           : unit Slice.Imm.t));
      [%expect {| |}];
      Expect_test_helpers_base.require_does_raise
        ~hide_positions:true
        ~here:[%here]
        (fun () ->
           ignore ((Slice.Imm.sub [@mode l v]) slice ~pos:#1L ~len:#3L : unit Slice.Imm.t));
      [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
      Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
        ignore
          ((Slice.Imm.unsafe_sub [@mode l v]) slice ~pos:#1L ~len:#3L : unit Slice.Imm.t));
      [%expect {| |}]
    ;;

    let%expect_test "get raises if i is out of bounds" =
      let%with slice = (Alloc.Imm.with_array [@alloc a]) [: 0; 1; 2; 3; 4 :] in
      let slice = (Slice.Imm.sub [@mode l]) slice ~pos:#1L ~len:#3L in
      Expect_test_helpers_base.require_does_raise
        ~hide_positions:true
        ~here:[%here]
        (fun () -> (Slice.Imm.get [@mode l v]) slice (-#1L) [@nontail]);
      [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
      Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
        printf "%d\n" ((Slice.Imm.unsafe_get [@mode l v]) slice (-#1L)));
      [%expect {| 0 |}];
      Expect_test_helpers_base.require_does_raise
        ~hide_positions:true
        ~here:[%here]
        (fun () -> (Slice.Imm.get [@mode l v]) slice #3L [@nontail]);
      [%expect {| "Assert_failure slice.ml:LINE:COL" |}];
      Expect_test_helpers_base.require_does_not_raise ~here:[%here] (fun () ->
        printf "%d\n" ((Slice.Imm.unsafe_get [@mode l v]) slice #3L));
      [%expect {| 4 |}]
    ;;]

    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read)]

    let%expect_test "compare" =
      let%with a = (Alloc.Imm.with_array [@kind bits32] [@alloc a]) [: #3l; #2l; #1l :] in
      (let%with b =
         (Alloc.Imm.with_array [@kind bits32] [@alloc a]) [: #1l; #2l; #3l :]
       in
       (let%with c =
          (Alloc.Imm.with_array [@kind bits32] [@alloc a]) [: #3l; #2l; #1l :]
        in
        let compare =
          (Slice.Imm.compare [@kind bits32] [@mode l v]) [%eta2 I32.compare [@mode l]]
        in
        Expect_test_helpers_base.require (compare a a = 0);
        Expect_test_helpers_base.require (compare a c = 0);
        Expect_test_helpers_base.require (compare c a = 0);
        Expect_test_helpers_base.require (compare b a < 0);
        Expect_test_helpers_base.require (compare c b > 0))
       [@nontail])
      [@nontail]
    ;;

    let%expect_test "equal" =
      let%with a = (Alloc.Imm.with_array [@kind bits64] [@alloc a]) [: #6L; #5L; #4L :] in
      (let%with b =
         (Alloc.Imm.with_array [@kind bits64] [@alloc a]) [: #4L; #5L; #6L :]
       in
       (let%with c =
          (Alloc.Imm.with_array [@kind bits64] [@alloc a]) [: #6L; #5L; #4L :]
        in
        let equal =
          (Slice.Imm.equal [@kind bits64] [@mode l v]) [%eta2 I64.equal [@mode l]]
        in
        Expect_test_helpers_base.require (equal a a);
        Expect_test_helpers_base.require (equal a c);
        Expect_test_helpers_base.require (equal c a);
        Expect_test_helpers_base.require (equal b a |> not);
        Expect_test_helpers_base.require (equal c b |> not))
       [@nontail])
      [@nontail]
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read)]
    [@@@alloc.default a @ l = (heap @ global, stack @ local)]

    let%expect_test "sexp_of" =
      let%with slice =
        (Alloc.Imm.with_array [@kind word] [@alloc a]) [: #9n; #8n; #7n :]
      in
      slice
      |> (Slice.Imm.sexp_of_t [@kind word] [@mode v] [@alloc a]) (fun i ->
        (Isize.sexp_of_t [@alloc a]) i [@exclave_if_stack a])
      |> print_s;
      [%expect {| (9 8 7) |}]
    ;;

    let%expect_test "single-element array (special-case on bytecode)" =
      let%with slice = (Alloc.Imm.with_array [@kind word] [@alloc a]) [: #5n :] in
      slice
      |> (Slice.Imm.sexp_of_t [@kind word] [@mode v] [@alloc a]) (fun i ->
        (Isize.sexp_of_t [@alloc a]) i [@exclave_if_stack a])
      |> print_s;
      [%expect {| (5) |}]
    ;;]
  end

  module%test Vs_array = struct
    module Slice_input = struct
      [@@@kind.default k' = tested_kinds]
      [@@@kind k = k' mod non_float]

      type ('a : k) t =
        { arr : ('a Iarray.t[@kind k']) @@ global
        ; subs : (#(l:i64 * r:i64) array[@sexp.opaque])
        (* Run several sub-slices of each generated array, so that we can run more tests
           with the time we have *)
        }
      [@@deriving sexp_of]

      open Base_quickcheck

      let quickcheck_generator gen_a =
        let open Generator.Let_syntax in
        let gen_a_thunk = Generator.Via_thunk.map gen_a ~f:(fun f () -> f) in
        let%bind len = Generator.int_inclusive 1 1000 in
        let%bind list = Generator.list_with_length gen_a_thunk ~length:len in
        let arr =
          (Array.of_list_map [@kind value_or_null k']) list ~f:(fun f -> f ())
          |> Iarray.unsafe_of_array__promise_no_mutation
        in
        let num_subs = min len 20 in
        let subs = Array.magic_create_uninitialized ~len:num_subs in
        let%bind () =
          let len = Int64.of_int len in
          for%bind i = 0 to num_subs - 1 do
            let open Int64.O in
            let%bind l = Generator.int64_inclusive 0L (len - 1L) in
            let%bind r = Generator.int64_inclusive l len in
            return (subs.(i) <- #(~l:(I64.unbox l), ~r:(I64.unbox r)))
          done
        in
        return { arr; subs }
      ;;

      let quickcheck_shrinker _ = Shrinker.atomic
    end

    let config : Base_quickcheck.Test.Config.t =
      let test_count =
        match Native_witness_kernel.am_on_native #() with
        | Native _ -> 150
        | Not_native -> 50
      in
      { Base_quickcheck.Test.default_config with test_count }
    ;;

    let indexed i s = [%sexp (i : int), (s : Sexp.t)]

    open Base_quickcheck.Export

    (* [Array.findi]'s [value_or_null] instance returns a boxed option of a boxed tuple,
       unlike the instances at all other kinds; wrap it so that every kind shares a common
       shape. *)
    module Array = struct
      include Array

      let findi arr ~f : (#(int * _) Option.t[@kind value_or_null & value_or_null]) =
        match Array.findi arr ~f with
        | None -> None
        | Some (i, x) -> Some #(i, x)
      ;;
    end

    (* Template-specialize the [elt] type and a [pred] over it. We'll be able to build the
       rest of the tests by templating in terms of these things *)
    type elt = int
    [@@deriving compare, sexp_of ~stackify, quickcheck ~generator ~shrinker]

    type elt = i64
    [@@kind bits64]
    [@@deriving compare, sexp_of ~stackify, quickcheck ~generator ~shrinker]

    type elt = i32
    [@@kind bits32]
    [@@deriving compare, sexp_of ~stackify, quickcheck ~generator ~shrinker]

    type elt = isize
    [@@kind word] [@@deriving compare, sexp_of ~stackify, quickcheck ~generator ~shrinker]

    type elt = f64
    [@@kind float64]
    [@@deriving compare, sexp_of ~stackify, quickcheck ~generator ~shrinker]

    type elt = f32
    [@@kind float32]
    [@@deriving compare, sexp_of ~stackify, quickcheck ~generator ~shrinker]

    let[@kind value_or_null] pred x = x % 3 = 0
    let[@kind bits64] pred x = I64.O.(x % #3L = #0L)
    let[@kind bits32] pred x = I32.O.(x % #3l = #0l)
    let[@kind word] pred x = Isize.O.(x % #3n = #0n)
    let[@kind float64] pred x = F64.O.(x < #0.5)
    let[@kind float32] pred x = F32.O.(x < #0.5s)

    (* Combine an index into an element, for testing the [*i] iteration functions without
       constructing sexps. *)
    let[@kind value_or_null] combinei i x = I64.to_int_exn i + x
    let[@kind bits64] combinei i x = I64.O.(i + x)
    let[@kind bits32] combinei i x = I32.O.(I64.to_i32_trunc i + x)
    let[@kind word] combinei i x = Isize.O.(I64.to_isize_trunc i + x)
    let[@kind float64] combinei i x = F64.O.(F64.of_i64 i + x)
    let[@kind float32] combinei i x = F32.O.(F64.to_f32 (F64.of_i64 i) + x)

    (* The tests are functorized over whether we test mutable or immutable slices, and
       instantiated for both below. *)
    module%template
      [@mode v = (read_write, immutable)]
      Test_vs_array (V : sig
        type ('a : any) ptr : k

        module Addr : sig
          type ('a : any) t : k

          [%%template:
          [@@@kind.default kp = tested_kinds]
          [@@@mode.default l = (global, local)]

          val get : ('a : kp). 'a t @ l -> 'a @ l @@ portable [@@zero_alloc]]
        end

        module Slice :
          Slice
          [@kind k] [@mode v]
          with type ('a : any) ptr := 'a ptr
           and type ('a : any) addr := 'a Addr.t

        [%%template:
        [@@@alloc.default _ @ l = (heap_global, stack_local)]

        val with_array
          : ('a : kw mod external64 non_float) 'b.
          'a iarray -> ('a Slice.t @ l -> 'b) @ local -> 'b
        [@@kind kw = base]]
      end) =
    struct
      open V

      [%%template
      [@@@kind k = tested_kinds]

      module [@kind k] Input = struct
        type t = ((elt[@kind k]) Slice_input.t[@kind k]) * (int * int)
        [@@deriving sexp_of, quickcheck ~generator ~shrinker]
      end

      let sexp_of_elt = (sexp_of_elt [@kind k])
      let pred = (pred [@kind k])
      let predi i x = i % 7 < 3 && (pred [@kind k]) x
      let equal_elt x y = (compare_elt [@kind k]) x y = 0
      let fopt x = if pred x then Some (sexp_of_elt x) else None
      let fopti i x = if predi i x then Some (indexed i (sexp_of_elt x)) else None

      (* Pair each element's sexp with whether it satisfies [pred], so that [List]'s
         [while] functions can serve as reference implementations for [Slice]'s. *)
      let elts_and_preds arr =
        List.init (Array.length arr) ~f:(fun i ->
          let x = Array.get arr i in
          pred x, sexp_of_elt x)
      ;;

      let elts_of_array arr =
        List.init (Array.length arr) ~f:(fun i -> sexp_of_elt (Array.get arr i))
      ;;

      let sexp_of_slice = [%sexp_of: (elt Slice.t[@kind k])]
      let sexp_of_addr addr = sexp_of_elt ((Addr.get [@kind k] [@mode local]) addr)
      let pred_addr addr = pred ((Addr.get [@kind k] [@mode local]) addr)

      let predi_addr i addr =
        predi (I64.to_int_exn i) ((Addr.get [@kind k] [@mode local]) addr)
      ;;

      let fopt_addr addr = Option_u.unbox (fopt ((Addr.get [@kind k] [@mode local]) addr))

      let fopti_addr i addr =
        Option_u.unbox
          (fopti (I64.to_int_exn i) ((Addr.get [@kind k] [@mode local]) addr))
      ;;

      let () =
        let module Input = Input [@kind k] in
        Base_quickcheck.Test.run_exn ~config (module Input) ~f:(fun (input : Input.t) ->
          let%tydi { arr; subs }, aux = input in
          (let%with full_slice = (with_array [@kind k]) arr in
           for i = 0 to Array.length subs - 1 do
             let #(~l, ~r) = subs.(i) in
             let slice = (Slice.slice [@kind k]) full_slice ~start:l ~end_excl:r in
             let arr = Iarray.unsafe_to_array__promise_no_mutation arr in
             let arr =
               (Array.sub [@kind k])
                 arr
                 ~pos:(I64.to_int_exn l)
                 ~len:(I64.to_int_exn r - I64.to_int_exn l)
             in
             let module _ = struct
               (* Generate [Test_input.t]s and check that the slice and array versions of
                  a function agree. *)
               let check ~f_slice ~f_arr ~compare =
                 assert (compare (f_slice slice aux) (f_arr arr aux))
               ;;

               (* Test [prefix] and friends. [take] may exceed the length of the slice to
                  exercise clamping, which [List]'s functions share; [take_arr] receives
                  the elements of the array as a list. *)
               let check_take ~take_slice ~take_arr =
                 check
                   ~f_slice:(fun slice ((_ : int), (j : int)) ->
                     let len = I64.to_int_exn (Slice.length slice) in
                     sexp_of_slice (take_slice slice (I64.of_int_exn (j % (len + 2)))))
                   ~f_arr:(fun arr ((_ : int), (j : int)) ->
                     let len = Array.length arr in
                     let take = j % (len + 2) in
                     [%sexp (take_arr (elts_of_array arr) ~take ~len : Sexp.t list)])
                   ~compare:[%equal: Sexp.t]
               ;;

               let%test_unit "prefix" =
                 check_take
                   ~take_slice:(fun slice len -> (Slice.prefix [@kind k]) slice ~len)
                   ~take_arr:(fun elts ~take ~len:_ -> List.take elts take)
               ;;

               let%test_unit "drop_prefix" =
                 check_take
                   ~take_slice:(fun slice len -> (Slice.drop_prefix [@kind k]) slice ~len)
                   ~take_arr:(fun elts ~take ~len:_ -> List.drop elts take)
               ;;

               let%test_unit "suffix" =
                 check_take
                   ~take_slice:(fun slice len -> (Slice.suffix [@kind k]) slice ~len)
                   ~take_arr:(fun elts ~take ~len -> List.drop elts (len - take))
               ;;

               let%test_unit "drop_suffix" =
                 check_take
                   ~take_slice:(fun slice len -> (Slice.drop_suffix [@kind k]) slice ~len)
                   ~take_arr:(fun elts ~take ~len -> List.take elts (len - take))
               ;;

               let%test_unit "split_at" =
                 check
                   ~f_slice:(fun slice ((_ : int), (j : int)) ->
                     let len = I64.to_int_exn (Slice.length slice) in
                     let #(x, y) =
                       (Slice.split_at [@kind k]) slice (I64.of_int_exn (j % (len + 2)))
                     in
                     sexp_of_slice x, sexp_of_slice y)
                   ~f_arr:(fun arr ((_ : int), (j : int)) ->
                     let len = Array.length arr in
                     let #(x, y) = List.split_n (elts_of_array arr) (j % (len + 2)) in
                     [%sexp (x : Sexp.t list)], [%sexp (y : Sexp.t list)])
                   ~compare:[%equal: Sexp.t * Sexp.t]
               ;;

               let%test_unit "iter" =
                 check
                   ~f_slice:(fun slice _ ->
                     let acc = ref ([] : ((elt[@kind k]) List.t[@kind k])) in
                     (Slice.iter [@kind k]) slice ~f:(fun addr ->
                       acc := (Addr.get [@kind k] [@mode local]) addr :: !acc);
                     !acc)
                   ~f_arr:(fun arr _ ->
                     let acc = ref ([] : ((elt[@kind k]) List.t[@kind k])) in
                     (Array.iter [@kind k]) arr ~f:(fun x -> acc := x :: !acc);
                     !acc)
                   ~compare:((List.equal [@kind k] [@mode local]) equal_elt)
               ;;

               let%test_unit "iteri" =
                 check
                   ~f_slice:(fun slice _ ->
                     let acc = ref ([] : ((elt[@kind k]) List.t[@kind k])) in
                     (Slice.iteri [@kind k]) slice ~f:(fun i addr ->
                       acc
                       := (combinei [@kind k]) i ((Addr.get [@kind k] [@mode local]) addr)
                          :: !acc);
                     !acc)
                   ~f_arr:(fun arr _ ->
                     let acc = ref ([] : ((elt[@kind k]) List.t[@kind k])) in
                     (Array.iteri [@kind k]) arr ~f:(fun i x ->
                       acc := (combinei [@kind k]) (I64.of_int_exn i) x :: !acc);
                     !acc)
                   ~compare:((List.equal [@kind k] [@mode local]) equal_elt)
               ;;

               let%test_unit "fold" =
                 check
                   ~f_slice:(fun slice _ ->
                     (Slice.fold [@kind k value_or_null])
                       slice
                       ~init:([] : ((elt[@kind k]) List.t[@kind k]))
                       ~f:(fun acc addr -> (Addr.get [@kind k] [@mode local]) addr :: acc))
                   ~f_arr:(fun arr _ ->
                     (Array.fold [@kind k value_or_null])
                       arr
                       ~init:([] : ((elt[@kind k]) List.t[@kind k]))
                       ~f:(fun acc x -> x :: acc))
                   ~compare:((List.equal [@kind k] [@mode local]) equal_elt)
               ;;

               let%test_unit "foldi" =
                 check
                   ~f_slice:(fun slice _ ->
                     (Slice.foldi [@kind k value_or_null])
                       slice
                       ~init:([] : ((elt[@kind k]) List.t[@kind k]))
                       ~f:(fun i acc addr ->
                         (combinei [@kind k]) i ((Addr.get [@kind k] [@mode local]) addr)
                         :: acc))
                   ~f_arr:(fun arr _ ->
                     (Array.foldi [@kind k value_or_null])
                       arr
                       ~init:([] : ((elt[@kind k]) List.t[@kind k]))
                       ~f:(fun i acc x ->
                         (combinei [@kind k]) (I64.of_int_exn i) x :: acc))
                   ~compare:((List.equal [@kind k] [@mode local]) equal_elt)
               ;;

               let%test_unit "find" =
                 check
                   ~f_slice:(fun slice _ ->
                     match (Slice.find [@kind k]) slice ~f:pred_addr with
                     | T #(None, _) -> None
                     | T #(Some, addr) -> Some (sexp_of_addr addr))
                   ~f_arr:(fun arr _ ->
                     (Option.map [@kind k value_or_null])
                       ((Array.find [@kind k]) arr ~f:pred)
                       ~f:sexp_of_elt)
                   ~compare:[%equal: Sexp.t option]
               ;;

               let%test_unit "findi" =
                 check
                   ~f_slice:(fun slice _ ->
                     match (Slice.findi [@kind k]) slice ~f:predi_addr with
                     | T #(None, _) -> None
                     | T #(Some, addr) -> Some (sexp_of_addr addr))
                   ~f_arr:(fun arr _ ->
                     match (Array.findi [@kind k]) arr ~f:predi with
                     | None -> None
                     | Some #(_, x) -> Some (sexp_of_elt x))
                   ~compare:[%equal: Sexp.t option]
               ;;

               let%test_unit "find_map" =
                 check
                   ~f_slice:(fun slice _ ->
                     Option_u.box
                       ((Slice.find_map [@kind k value_or_null]) slice ~f:fopt_addr))
                   ~f_arr:(fun arr _ ->
                     (Array.find_map [@kind k value_or_null]) arr ~f:fopt)
                   ~compare:[%equal: Sexp.t option]
               ;;

               let%test_unit "find_mapi" =
                 check
                   ~f_slice:(fun slice _ ->
                     Option_u.box
                       ((Slice.find_mapi [@kind k value_or_null]) slice ~f:fopti_addr))
                   ~f_arr:(fun arr _ ->
                     (Array.find_mapi [@kind k value_or_null]) arr ~f:fopti)
                   ~compare:[%equal: Sexp.t option]
               ;;

               let%test_unit "exists" =
                 check
                   ~f_slice:(fun slice _ -> (Slice.exists [@kind k]) slice ~f:pred_addr)
                   ~f_arr:(fun arr _ -> (Array.exists [@kind k]) arr ~f:pred)
                   ~compare:[%equal: bool]
               ;;

               let%test_unit "existsi" =
                 check
                   ~f_slice:(fun slice _ -> (Slice.existsi [@kind k]) slice ~f:predi_addr)
                   ~f_arr:(fun arr _ -> (Array.existsi [@kind k]) arr ~f:predi)
                   ~compare:[%equal: bool]
               ;;

               let%test_unit "for_all" =
                 check
                   ~f_slice:(fun slice _ -> (Slice.for_all [@kind k]) slice ~f:pred_addr)
                   ~f_arr:(fun arr _ -> (Array.for_all [@kind k]) arr ~f:pred)
                   ~compare:[%equal: bool]
               ;;

               let%test_unit "for_alli" =
                 check
                   ~f_slice:(fun slice _ ->
                     (Slice.for_alli [@kind k]) slice ~f:predi_addr)
                   ~f_arr:(fun arr _ -> (Array.for_alli [@kind k]) arr ~f:predi)
                   ~compare:[%equal: bool]
               ;;

               let%test_unit "count" =
                 check
                   ~f_slice:(fun slice _ ->
                     I64.to_int_exn ((Slice.count [@kind k]) slice ~f:pred_addr))
                   ~f_arr:(fun arr _ -> (Array.count [@kind k]) arr ~f:pred)
                   ~compare:[%equal: int]
               ;;

               let%test_unit "counti" =
                 check
                   ~f_slice:(fun slice _ ->
                     I64.to_int_exn ((Slice.counti [@kind k]) slice ~f:predi_addr))
                   ~f_arr:(fun arr _ -> (Array.counti [@kind k]) arr ~f:predi)
                   ~compare:[%equal: int]
               ;;

               let%test_unit "take_while" =
                 check
                   ~f_slice:(fun slice _ ->
                     sexp_of_slice
                       ((Slice.take_while [@kind k]) slice ~f:pred_addr) [@nontail])
                   ~f_arr:(fun arr _ ->
                     elts_and_preds arr
                     |> List.take_while ~f:fst
                     |> List.map ~f:snd
                     |> [%sexp_of: Sexp.t list])
                   ~compare:[%equal: Sexp.t]
               ;;

               let%test_unit "drop_while" =
                 check
                   ~f_slice:(fun slice _ ->
                     sexp_of_slice
                       ((Slice.drop_while [@kind k]) slice ~f:pred_addr) [@nontail])
                   ~f_arr:(fun arr _ ->
                     elts_and_preds arr
                     |> List.drop_while ~f:fst
                     |> List.map ~f:snd
                     |> [%sexp_of: Sexp.t list])
                   ~compare:[%equal: Sexp.t]
               ;;

               let%test_unit "split_while" =
                 check
                   ~f_slice:(fun slice _ ->
                     let #(x, y) = (Slice.split_while [@kind k]) slice ~f:pred_addr in
                     sexp_of_slice x, sexp_of_slice y)
                   ~f_arr:(fun arr _ ->
                     let x, y = List.split_while (elts_and_preds arr) ~f:fst in
                     ( [%sexp_of: Sexp.t list] (List.map x ~f:snd)
                     , [%sexp_of: Sexp.t list] (List.map y ~f:snd) ))
                   ~compare:[%equal: Sexp.t * Sexp.t]
               ;;
             end
             in
             ()
           done)
          [@nontail])
      ;;]
    end

    module _ = Test_vs_array (struct
        type ('a : any) ptr = 'a Ptr.t

        module Addr = Addr
        module Slice = Slice
        include Alloc
      end)

    module _ = Test_vs_array [@mode immutable] (struct
        type ('a : any) ptr = 'a Ptr.Imm.t

        module Addr = Addr.Imm
        module Slice = Slice.Imm
        include Alloc.Imm
      end)
  end
end

(* Kind-templated wrappers around the layout-polymorphic getters, which cannot be passed
   to [Test] directly. *)
module Ptr_for_test = struct
  include Ptr

  [%%template
  [@@@kind.default kp = tested_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read)]

  let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
    (Ox_kernel.Ptr.unsafe_get [@mode v]) t [@exclave_if_local l]
  ;;]

  module Imm = struct
    include Ptr.Imm

    [%%template
    [@@@kind.default kp = tested_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

    let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
      (Ox_kernel.Ptr.Imm.unsafe_get [@mode v]) t [@exclave_if_local l]
    ;;]
  end
end

module Addr_for_test = struct
  include Addr

  [%%template
  [@@@kind.default kp = tested_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read)]

  let[@inline] get (type a : kp) (t : a t @ l v) =
    (Ox_kernel.Addr.get [@mode v]) t [@exclave_if_local l]
  ;;]

  module Imm = struct
    include Addr.Imm

    [%%template
    [@@@kind.default kp = tested_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

    let[@inline] get (type a : kp) (t : a t @ l v) =
      (Ox_kernel.Addr.Imm.get [@mode v]) t [@exclave_if_local l]
    ;;]
  end
end

module _ =
  Test [@kind value_or_null & bits64] (Ptr_for_test) (Addr_for_test) (Slice) (Alloc.Val)

module%test [@tags "no-js"] _ = struct
  module Native = struct
    let n = Native_witness_kernel.am_on_native_exn #()
  end

  open Native

  module Slice = struct
    include Slice

    module Ext = struct
      include Ext

      let empty () = empty n ()

      module Imm = struct
        include Imm

        let empty () = empty n ()
      end
    end
  end

  module Alloc_ext = Alloc.Ext (Native)

  module Ptr_ext_for_test = struct
    include Ptr.Ext

    [%%template
    [@@@kind.default kp = tested_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read)]

    let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
      (Ox_kernel.Ptr.Ext.unsafe_get [@mode v]) t [@exclave_if_local l]
    ;;]

    module Imm = struct
      include Ptr.Ext.Imm

      [%%template
      [@@@kind.default kp = tested_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

      let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
        (Ox_kernel.Ptr.Ext.Imm.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]
    end
  end

  module Addr_ext_for_test = struct
    include Addr.Ext

    [%%template
    [@@@kind.default kp = tested_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read)]

    let[@inline] get (type a : kp) (t : a t @ l v) =
      (Ox_kernel.Addr.Ext.get [@mode v]) t [@exclave_if_local l]
    ;;]

    module Imm = struct
      include Addr.Ext.Imm

      [%%template
      [@@@kind.default kp = tested_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

      let[@inline] get (type a : kp) (t : a t @ l v) =
        (Ox_kernel.Addr.Ext.Imm.get [@mode v]) t [@exclave_if_local l]
      ;;]
    end
  end

  module _ =
    Test [@kind bits64] (Ptr_ext_for_test) (Addr_ext_for_test) (Slice.Ext) (Alloc_ext)

  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let%expect_test "of_ext" =
    let%with slice =
      (Alloc_ext.with_array [@kind word] [@alloc a]) [: -#1n; -#1n; -#1n :]
    in
    let slice = (Slice.of_ext [@mode l]) slice in
    print_s [%sexp (Slice.length slice : i64)];
    [%expect {| 3 |}];
    (Slice.set [@kind word]) slice #0L #2n;
    (Slice.set [@kind word]) slice #1L #1n;
    (Slice.set [@kind word]) slice #2L #0n;
    print_s
      [%sexp
        [ ((Slice.get [@kind word] [@mode l]) slice #0L : isize)
        ; ((Slice.get [@kind word] [@mode l]) slice #1L : isize)
        ; ((Slice.get [@kind word] [@mode l]) slice #2L : isize)
        ]];
    [%expect {| (2 1 0) |}]
  ;;

  let%expect_test "to_ext is [Some] for bigstring" =
    let bs = Base_bigstring.of_string "x" in
    (let%with.tilde gen = Slice.with_bigstring bs in
     match (Slice.to_ext [@mode local]) n gen with
     | T #(None, _) -> failwith "expected [Some _]"
     | T #(Some, ext) ->
       print_s
         [%sexp
           (U8.to_char ((Slice.Ext.unsafe_get [@kind bits8] [@mode local]) ext #0L)
            : char)];
       (Slice.Ext.set [@kind bits8]) ext #0L (U8.of_char 'y');
       ());
    [%expect {| x |}];
    print_s [%sexp (bs : Base_bigstring.t)];
    [%expect {| y |}]
  ;;

  let%expect_test "to_ext is [None] for GC-managed array" =
    let%with gen = (Alloc.Val.with_array [@kind word] [@alloc a]) [: #1n :] in
    match (Slice.to_ext [@mode l]) n gen with
    | T #(None, _) -> ()
    | T #(Some, _) -> failwith "expected [None]"
  ;;

  let%expect_test "to_ext is [Some] for empty slice" =
    match (Slice.to_ext [@mode l]) n (Slice.empty () : int slice) with
    | T #(None, _) -> failwith "expected [Some _]"
    | T #(Some, _) -> ()
  ;;

  let%expect_test "to_ext is [None] for slice of empty OCaml array" =
    (* Unlike [Slice.empty], a slice of an empty OCaml array points into managed memory. *)
    match (Slice.to_ext [@mode l]) n ((Slice.of_array [@mode l]) ([||] : int array)) with
    | T #(None, _) -> ()
    | T #(Some, _) -> failwith "expected [None]"
  ;;]

  module%test Imm = struct
    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read, immutable)]

    let%expect_test "of_ext" =
      let%with slice =
        (Alloc_ext.Imm.with_array [@kind word] [@alloc a]) [: #2n; #1n; #0n :]
      in
      let slice = (Slice.Imm.of_ext [@mode l]) slice in
      print_s [%sexp (Slice.Imm.length slice : i64)];
      [%expect {| 3 |}];
      print_s
        [%sexp
          [ ((Slice.Imm.get [@kind word] [@mode l v]) slice #0L : isize)
          ; ((Slice.Imm.get [@kind word] [@mode l v]) slice #1L : isize)
          ; ((Slice.Imm.get [@kind word] [@mode l v]) slice #2L : isize)
          ]];
      [%expect {| (2 1 0) |}]
    ;;

    let%expect_test "to_ext is [Some] for ext array" =
      let%with ext = (Alloc_ext.Imm.with_array [@kind word] [@alloc a]) [: #1n :] in
      let gen = (Slice.Imm.of_ext [@mode l v] [@alert "-offheap_generic"]) ext in
      (match (Slice.Imm.to_ext [@mode l v]) n gen with
       | T #(None, _) -> failwith "expected [Some _]"
       | T #(Some, ext) ->
         print_s [%sexp ((Slice.Ext.Imm.get [@kind word] [@mode l v]) ext #0L : isize)]);
      [%expect {| 1 |}]
    ;;

    let%expect_test "to_ext is [None] for GC-managed array" =
      let%with gen = (Alloc.Val.Imm.with_array [@kind word] [@alloc a]) [: #1n :] in
      match (Slice.Imm.to_ext [@mode l v]) n gen with
      | T #(None, _) -> ()
      | T #(Some, _) -> failwith "expected [None]"
    ;;

    let%expect_test "to_ext is [Some] for empty slice" =
      match (Slice.Imm.to_ext [@mode l v]) n (Slice.Imm.empty () : int slice_imm) with
      | T #(None, _) -> failwith "expected [Some _]"
      | T #(Some, _) -> ()
    ;;

    let%expect_test "to_ext is [None] for slice of empty OCaml iarray" =
      (* Unlike [Slice.Imm.empty], a slice of an empty OCaml array points into managed
         memory. *)
      match
        (Slice.Imm.to_ext [@mode l])
          n
          ((Slice.Imm.of_iarray [@mode l]) ([::] : int iarray))
      with
      | T #(None, _) -> ()
      | T #(Some, _) -> failwith "expected [None]"
    ;;]
  end
end

[%%template
[@@@alloc a @ l = (heap_global, stack_local)]

let%expect_test "of_array" =
  let slice = (Slice.of_array [@kind word] [@mode l]) [| -#1n; -#1n; -#1n |] in
  print_s [%sexp (Slice.length slice : i64)];
  [%expect {| 3 |}];
  (Slice.set [@kind word]) slice #0L #2n;
  (Slice.set [@kind word]) slice #1L #1n;
  (Slice.set [@kind word]) slice #2L #0n;
  print_s
    [%sexp
      [ ((Slice.get [@kind word] [@mode l]) slice #0L : isize)
      ; ((Slice.get [@kind word] [@mode l]) slice #1L : isize)
      ; ((Slice.get [@kind word] [@mode l]) slice #2L : isize)
      ]];
  [%expect {| (2 1 0) |}]
;;

let%expect_test "of_bytes" =
  let slice = (Slice.of_bytes [@mode l]) (Bytes.make 3 '\xFF') in
  print_s [%sexp (Slice.length slice : i64)];
  [%expect {| 3 |}];
  (Slice.set [@kind bits8]) slice #0L (U8.of_char 'a');
  (Slice.set [@kind bits8]) slice #1L (U8.of_char 'b');
  (Slice.set [@kind bits8]) slice #2L (U8.of_char 'c');
  print_s
    [%sexp
      [ ((Slice.get [@kind bits8] [@mode l]) slice #0L : u8)
      ; ((Slice.get [@kind bits8] [@mode l]) slice #1L : u8)
      ; ((Slice.get [@kind bits8] [@mode l]) slice #2L : u8)
      ]];
  [%expect {| (97 98 99) |}]
;;

let%expect_test "modify" =
  let slice = (Slice.of_array [@mode l]) [| "one"; "two"; "three" |] in
  print_s ([%sexp (slice : string slice)] [@alloc stack]);
  [%expect {| (one two three) |}];
  Slice.modify slice #0L "four";
  Slice.modify slice #1L "five";
  Slice.modify slice #2L "six";
  print_s ([%sexp (slice : string slice)] [@alloc stack]);
  [%expect {| (four five six) |}]
;;

let%expect_test "modify (value_or_null mod external64)" =
  let slice = (Slice.of_array [@mode l]) [| 1; 2; 3 |] in
  print_s ([%sexp (slice : int slice)] [@alloc stack]);
  [%expect {| (1 2 3) |}];
  (Slice.modify [@kind value_or_null mod external64]) slice #0L 4;
  (Slice.modify [@kind value_or_null mod external64]) slice #1L 5;
  (Slice.modify [@kind value_or_null mod external64]) slice #2L 6;
  print_s ([%sexp (slice : int slice)] [@alloc stack]);
  [%expect {| (4 5 6) |}]
;;]

module%test Imm = struct
  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]
  [@@@mode v = (read_write, read, write, immutable)]

  let%expect_test "of_iarray" =
    let slice = (Slice.Imm.of_iarray [@kind word] [@mode l v]) [: #2n; #1n; #0n :] in
    print_s [%sexp (Slice.Imm.length slice : i64)];
    [%expect {| 3 |}];
    print_s
      [%sexp
        [ ((Slice.Imm.get [@kind word] [@mode l v]) slice #0L : isize)
        ; ((Slice.Imm.get [@kind word] [@mode l v]) slice #1L : isize)
        ; ((Slice.Imm.get [@kind word] [@mode l v]) slice #2L : isize)
        ]];
    [%expect {| (2 1 0) |}]
  ;;

  let%expect_test "of_string" =
    let slice = (Slice.Imm.of_string [@mode l]) "abc" in
    print_s [%sexp (Slice.Imm.length slice : i64)];
    [%expect {| 3 |}];
    print_s
      [%sexp
        [ ((Slice.Imm.get [@kind bits8] [@mode l v]) slice #0L : u8)
        ; ((Slice.Imm.get [@kind bits8] [@mode l v]) slice #1L : u8)
        ; ((Slice.Imm.get [@kind bits8] [@mode l v]) slice #2L : u8)
        ]];
    [%expect {| (97 98 99) |}]
  ;;]
end

(* The generic [with_bigstring] should work on JSOO *)
let%expect_test "with_bigstring" =
  let buf = Base_bigstring.of_string "xyz" in
  (let%with.tilde slice = Slice.with_bigstring buf in
   for%loop i = #0L to #2L do
     (Slice.get [@kind bits8] [@mode local]) slice i
     |> U8.to_char
     |> Char.uppercase
     |> U8.of_char
     |> (Slice.set [@kind bits8]) slice i
   done)
  [@nontail];
  print_s [%sexp (buf : Base_bigstring.t)];
  [%expect {| XYZ |}]
;;

(* [Ext.with_bigstring] remains native-only *)
let%expect_test ("Ext.with_bigstring" [@tags "no-js"]) =
  let n = Native_witness_kernel.am_on_native_exn #() in
  let buf = Base_bigstring.of_string "xyz" in
  (let%with.tilde slice = Slice.Ext.with_bigstring n buf in
   for%loop i = #0L to #2L do
     (Slice.Ext.get [@kind bits8] [@mode local]) slice i
     |> U8.to_char
     |> Char.uppercase
     |> U8.of_char
     |> (Slice.Ext.set [@kind bits8]) slice i
   done)
  [@nontail];
  print_s [%sexp (buf : Base_bigstring.t)];
  [%expect {| XYZ |}]
;;]
