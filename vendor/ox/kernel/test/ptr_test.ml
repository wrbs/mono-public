open! Base
open! Ox_kernel
open Stdio

[%%template
[@@@kind_set.define tested_kinds = (base_or_null, bits8, bits16, void, bits64 & bits64)]

let sexp_of_char_u c = c |> Stdlib_stable.Char_u.to_char |> [%sexp_of: char]

[%%template
type elt = i8 [@@kind bits8] [@@deriving sexp_of]
type elt = i16 [@@kind bits16] [@@deriving sexp_of]
type elt = i32 [@@kind bits32] [@@deriving sexp_of]
type elt = i64 [@@kind bits64] [@@deriving sexp_of]
type elt = f32 [@@kind float32] [@@deriving sexp_of]
type elt = f64 [@@kind float64] [@@deriving sexp_of]
type elt = int [@@kind value_or_null] [@@deriving sexp_of]
type elt = vnit [@@kind void] [@@deriving sexp_of]
type elt = isize [@@kind word] [@@deriving sexp_of]]

module type%template
  [@kind k = (value_or_null & bits64, bits64)]
  [@mode (v, v') = ((read_write, read), (immutable, write))]
  Ptr_s = sig
  include Ox_kernel.Ptr.S [@kind k] [@mode v]

  (* For writing tests that care about the numeric value of pointer. For [Ptr] this is
     implemented via [Ptr.Ext] below. *)
  val create : Native_witness_kernel.t -> I64.t -> 'a t

  (* Abstracts over whether [null] is currently available (always available for generic
     [ptr]s and available on native only for external [ptr]s). *)
  val null : ('a : any). unit -> 'a t [@@zero_alloc]

  (* External and generic pointers expose that they use different [[@@layout_poly]]
     [get]/[set] primitives, so to abstract over the two we accept kind-templated bindings
     instead. *)
  [%%template:
  [@@@kind.default kp = tested_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read, v, v')]

  val unsafe_get : ('a : kp). 'a t @ l v -> 'a @ l v [@@zero_alloc]]
end

module%template
  [@kind k = (value_or_null & bits64, bits64)]
  Test
    (Ptr : sig
       include
         Ptr_s
         [@kind k] [@mode read_write]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t

       module Imm :
         Ptr_s
         [@kind k] [@mode immutable]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t

       include
         Ox_kernel.Ptr.Mut
         with type ('a : any) imm := 'a Imm.t
          and type ('a : any) t := 'a t

       [%%template:
       [@@@kind.default kp = tested_kinds]

       val unsafe_set : ('a : kp mod external64). 'a t @ local write -> 'a -> unit
       [@@zero_alloc]]
     end)
    (Slice : sig
       include
         Ox_kernel.Slice.S
         [@kind k] [@mode read_write]
         with type ('a : any) ptr := 'a Ptr.t

       module Imm :
         Ox_kernel.Slice.S
         [@kind k] [@mode immutable]
         with type ('a : any) ptr := 'a Ptr.Imm.t
     end)
    (Alloc : Alloc.S_with_imm
             with type ('a : any) t := 'a Slice.t
              and type ('a : any) Imm.t := 'a Slice.Imm.t) =
struct
  (* Note that we don't test [_ Ptr.t @ read] as thoroughly as other modes, but do
     exercise it in the [of_imm] test below. *)

  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let%expect_test "with bytes" =
    let%with #(buf, slice) = (Alloc.with_bytes [@alloc a]) "\000\000\000" in
    let ptr = (Slice.ptr [@mode l]) slice in
    (Ptr.unsafe_set [@kind bits8]) ptr (U8.of_char 'a');
    let ptr = (Ptr.advance [@kind bits8] [@mode l]) ptr ~by:#1L in
    (Ptr.unsafe_set [@kind bits8]) ptr (U8.of_char 'b');
    let ptr = (Ptr.advance [@kind bits8] [@mode l]) ptr ~by:#1L in
    (Ptr.unsafe_set [@kind bits8]) ptr (U8.of_char 'c');
    (* NB: This sexp _must_ be stack allocated, because [buf] will be cleaned up after the
       callback finishes. Our [@ global] access to it in the [a = heap] case is unsafe in
       this sense and for testing purposes only; see the comment in [alloc_intf.ml] *)
    print_s (([%sexp_of: bytes] [@alloc stack]) buf);
    [%expect {| abc |}]
  ;;

  let%expect_test "with array" =
    let%with slice = (Alloc.with_array [@kind word] [@alloc a]) [: #0n; #0n; #0n :] in
    let fst = (Slice.ptr [@mode l]) slice in
    (Ptr.unsafe_set [@kind word]) fst (-#1n);
    let snd = (Ptr.advance [@kind word] [@mode l]) fst ~by:#1L in
    (Ptr.unsafe_set [@kind word]) snd (-#2n);
    let trd = (Ptr.advance [@kind word] [@mode l]) fst ~by:#2L in
    (Ptr.unsafe_set [@kind word]) trd (-#3n);
    print_s
      [%sexp
        [ ((Ptr.unsafe_get [@kind word] [@mode l]) fst : isize)
        ; ((Ptr.unsafe_get [@kind word] [@mode l]) snd : isize)
        ; ((Ptr.unsafe_get [@kind word] [@mode l]) trd : isize)
        ]];
    [%expect {| (-1 -2 -3) |}]
  ;;

  let%expect_test "deepen" =
    let%with #(fst, _) = (Alloc.with_pair [@kind bits64] [@alloc a]) ~fst:#1L ~snd:#2L in
    let%with #(snd, _) = (Alloc.with_pair [@kind bits64] [@alloc a]) ~fst:#3L ~snd:#4L in
    let%with #(_, slice) =
      (Alloc.with_pair [@kind bits64 & bits64] [@alloc a]) ~fst ~snd
    in
    let ptr =
      (Slice.ptr [@mode l]) slice
      |> (Ptr.advance [@kind bits64 & bits64] [@mode l]) ~by:#1L
    in
    let ptr = (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#snd)) in
    print_s [%sexp ((Ptr.unsafe_get [@kind bits64] [@mode l]) ptr : i64)];
    [%expect {| 4 |}];
    (Ptr.unsafe_set [@kind bits64]) ptr #5L;
    print_s [%sexp ((Ptr.unsafe_get [@kind bits64] [@mode l]) ptr : i64)];
    [%expect {| 5 |}]
  ;;

  let%expect_test "reinterpret_type" =
    let%with slice = (Alloc.with_array [@alloc a]) [: 'a'; 'b'; 'c' :] in
    let ptr = (Slice.ptr [@mode l]) slice in
    print_s [%sexp ((Ptr.unsafe_get [@mode l]) ptr : char)];
    [%expect {| a |}];
    let ptr : int Ptr.t = Ptr.reinterpret_type ptr in
    print_s [%sexp ((Ptr.unsafe_get [@mode l]) ptr : int)];
    [%expect {| 97 |}]
  ;;

  let%expect_test ("reinterpret_kind" [@tags "no-js"]) =
    let n = Native_witness_kernel.am_on_native_exn #() in
    let%with #(buf, slice) = (Alloc.with_bytes [@alloc a]) "\xFF\xFF" in
    let ptr = (Ptr.reinterpret_kind [@mode l]) n ((Slice.ptr [@mode l]) slice) in
    print_s [%sexp ((Ptr.unsafe_get [@kind bits16] [@mode l]) ptr : i16)];
    [%expect {| -1 |}];
    (Ptr.unsafe_set [@kind bits16]) ptr #0x6968S;
    print_s ([%sexp (buf : bytes)] [@alloc stack]);
    [%expect {| hi |}];
    let ptr = (Ptr.reinterpret_kind [@mode l]) n ptr in
    (Ptr.unsafe_set [@kind bits8]) ptr #0x79s;
    let ptr = (Ptr.advance [@kind bits8] [@mode l]) ptr ~by:#1L in
    (Ptr.unsafe_set [@kind bits8]) ptr #0x6Fs;
    print_s (([%sexp_of: bytes] [@alloc stack]) buf);
    [%expect {| yo |}]
  ;;

  let%expect_test "of_imm" =
    let%with slice =
      (Alloc.with_array [@kind bits8] [@alloc a]) [: #'a'; #'b'; #'c'; #'d' :]
    in
    let fst = (Slice.ptr [@mode l]) slice in
    print_s [%sexp ((Ptr.unsafe_get [@kind bits8] [@mode l read]) fst : char#)];
    [%expect {| a |}];
    let snd = (Ptr.advance [@kind bits8] [@mode l read]) fst ~by:#1L in
    print_s [%sexp ((Ptr.unsafe_get [@kind bits8] [@mode l read]) snd : char#)];
    [%expect {| b |}];
    let fth = (Ptr.advance [@kind bits8] [@mode l read]) snd ~by:#2L in
    print_s [%sexp ((Ptr.unsafe_get [@kind bits8] [@mode l read]) fth : char#)];
    [%expect {| d |}]
  ;;

  let%expect_test ("can read and write void at any address without segfault"
    [@tags "no-js"])
    =
    let null = Ptr.null () in
    (Ptr.unsafe_set [@kind void]) null (Vnit.unbox ());
    print_s [%sexp ((Ptr.unsafe_get [@kind void] [@mode l]) (Ptr.null ()) : vnit)];
    [%expect {| () |}]
  ;;]

  let%expect_test ("with bigarray1" [@tags "no-js"]) =
    let n = Native_witness_kernel.am_on_native_exn #() in
    let buf = Base_bigstring.of_string "\000\000\000" in
    (let%with.tilde ptr = Ptr.magic_with_bigarray1 n buf in
     (Ptr.unsafe_set [@kind bits8]) ptr (U8.of_char 'a');
     let ptr = (Ptr.advance [@kind bits8] [@mode local]) ptr ~by:#1L in
     (Ptr.unsafe_set [@kind bits8]) ptr (U8.of_char 'b');
     let ptr = (Ptr.advance [@kind bits8] [@mode local]) ptr ~by:#1L in
     (Ptr.unsafe_set [@kind bits8]) ptr (U8.of_char 'c') [@nontail])
    [@nontail];
    print_s ([%sexp_of: Base_bigstring.t] buf);
    [%expect {| abc |}]
  ;;

  let%expect_test "is_null" =
    Expect_test_helpers_base.require (Ptr.is_null (Ptr.null ()));
    let%with slice = Alloc.with_array [::] in
    let ptr = Slice.ptr slice in
    Expect_test_helpers_base.require (not (Ptr.is_null ptr));
    Expect_test_helpers_base.require
      (not (Ptr.is_null ((Ptr.advance [@mode local]) ptr ~by:#1L)))
  ;;

  [%%template
  let[@kind bits8] arr = [: #1s; #2s :]
  let[@kind bits16] arr = [: #1S; #2S :]
  let[@kind bits32] arr = [: #1l; #2l :]
  let[@kind bits64] arr = [: #1L; #2L :]
  let[@kind float32] arr = [: #1.s; #2.s :]
  let[@kind float64] arr = [: #1.; #2. :]
  let[@kind value_or_null] arr = [: 1; 2 :]
  let[@kind void] arr = ""
  let[@kind word] arr = [: #1n; #2n :]

  let[@kind k = void] with_arr_for_swap n f =
    Alloc.with_bytes (arr [@kind k]) (fun #(_, slice) ->
      f (Ptr.reinterpret_kind n (Slice.ptr slice)))
  ;;

  let[@kind k = (base_or_null, bits8, bits16)] with_arr_for_swap () f =
    (Alloc.with_array [@kind k]) (arr [@kind k]) (fun slice -> f (Slice.ptr slice))
  ;;

  [@@@kind.default k = (base_or_null, bits8, bits16, void)]

  let swap_and_print_first_two_arr_elts_via_set x ~unsafe_set =
    let%with fst = (with_arr_for_swap [@kind k]) x in
    let snd = (Ptr.advance [@kind k]) fst ~by:#1L in
    let fst_elt = (Ptr.unsafe_get [@kind k]) fst in
    let snd_elt = (Ptr.unsafe_get [@kind k]) snd in
    print_s [%sexp [ (fst_elt : (elt[@kind k])); (snd_elt : (elt[@kind k])) ]];
    unsafe_set fst snd_elt;
    unsafe_set snd fst_elt;
    print_s
      [%sexp
        [ ((Ptr.unsafe_get [@kind k]) fst : (elt[@kind k]))
        ; ((Ptr.unsafe_get [@kind k]) snd : (elt[@kind k]))
        ]]
  ;;

  (* Like [swap_and_print_first_two_arr_elts_via_set], but takes a swap function directly
     rather than performing the swap with [unsafe_set]. *)
  let swap_and_print_first_two_arr_elts_via_swap x ~swap =
    let%with fst = (with_arr_for_swap [@kind k]) x in
    let snd = (Ptr.advance [@kind k]) fst ~by:#1L in
    print_s
      [%sexp
        [ ((Ptr.unsafe_get [@kind k]) fst : (elt[@kind k]))
        ; ((Ptr.unsafe_get [@kind k]) snd : (elt[@kind k]))
        ]];
    swap fst snd;
    print_s
      [%sexp
        [ ((Ptr.unsafe_get [@kind k]) fst : (elt[@kind k]))
        ; ((Ptr.unsafe_get [@kind k]) snd : (elt[@kind k]))
        ]]
  ;;]

  [%%template
  [@@@kind k = void]

  let%expect_test ("advance and unsafe_set" [@tags "no-js"]) =
    let n = Native_witness_kernel.am_on_native_exn #() in
    (swap_and_print_first_two_arr_elts_via_set [@kind k])
      n
      ~unsafe_set:(Ptr.unsafe_set [@kind k]);
    [%expect
      {|
      (() ())
      (() ())
      |}]
  ;;]

  [%%template
  [@@@kind k = (base_or_null, bits8, bits16)]

  let%expect_test "advance and unsafe_set" =
    (swap_and_print_first_two_arr_elts_via_set [@kind k])
      ()
      ~unsafe_set:(Ptr.unsafe_set [@kind k]);
    [%expect
      {|
      (1 2)
      (2 1)
      |}]
  ;;]

  [%%template
  [@@@kind k = void]

  let%expect_test ("unsafe_swap" [@tags "no-js"]) =
    let n = Native_witness_kernel.am_on_native_exn #() in
    (swap_and_print_first_two_arr_elts_via_swap [@kind k])
      n
      ~swap:(Ptr.unsafe_swap [@kind k]);
    [%expect
      {|
      (() ())
      (() ())
      |}]
  ;;]

  [%%template
  [@@@kind k = (base_or_null, bits8, bits16)]

  let%expect_test "unsafe_swap" =
    (swap_and_print_first_two_arr_elts_via_swap [@kind k])
      ()
      ~swap:(Ptr.unsafe_swap [@kind k]);
    [%expect
      {|
      (1 2)
      (2 1)
      |}]
  ;;]

  module%test Imm = struct
    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read, write, immutable)]

    let%expect_test "with bytes" =
      let%with #(_, slice) = (Alloc.Imm.with_bytes [@alloc a]) "abc" in
      let fst = (Slice.Imm.ptr [@mode l]) slice in
      print_s
        [%sexp (U8.to_char ((Ptr.Imm.unsafe_get [@kind bits8] [@mode l v]) fst) : char)];
      [%expect {| a |}];
      let snd = (Ptr.Imm.advance [@kind bits8] [@mode l v]) fst ~by:#1L in
      print_s
        [%sexp (U8.to_char ((Ptr.Imm.unsafe_get [@kind bits8] [@mode l v]) snd) : char)];
      [%expect {| b |}];
      let trd = (Ptr.Imm.advance [@kind bits8] [@mode l v]) snd ~by:#1L in
      print_s
        [%sexp (U8.to_char ((Ptr.Imm.unsafe_get [@kind bits8] [@mode l v]) trd) : char)];
      [%expect {| c |}]
    ;;

    let%expect_test "with array" =
      let%with slice =
        (Alloc.Imm.with_array [@kind word] [@alloc a]) [: #1n; #2n; #3n :]
      in
      let fst = (Slice.Imm.ptr [@mode l]) slice in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@kind word] [@mode l v]) fst : isize)];
      [%expect {| 1 |}];
      let snd = (Ptr.Imm.advance [@kind word] [@mode l v]) fst ~by:#1L in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@kind word] [@mode l v]) snd : isize)];
      [%expect {| 2 |}];
      let trd = (Ptr.Imm.advance [@kind word] [@mode l v]) fst ~by:#2L in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@kind word] [@mode l v]) trd : isize)];
      [%expect {| 3 |}]
    ;;

    let%expect_test "deepen" =
      let%with #(fst, _) =
        (Alloc.Imm.with_pair [@kind bits64] [@alloc a]) ~fst:#1L ~snd:#2L
      in
      let%with #(snd, _) =
        (Alloc.Imm.with_pair [@kind bits64] [@alloc a]) ~fst:#3L ~snd:#4L
      in
      let%with #(_, slice) =
        (Alloc.Imm.with_pair [@kind bits64 & bits64] [@alloc a]) ~fst ~snd
      in
      let ptr = (Slice.Imm.ptr [@mode l]) slice in
      let ptr = (Ptr.Imm.deepen [@mode l v]) ptr ~f:(fun idx -> (.idx_imm(idx).#snd)) in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@kind bits64] [@mode l v]) ptr : i64)];
      [%expect {| 2 |}]
    ;;

    let%expect_test "reinterpret_type" =
      let%with slice = (Alloc.Imm.with_array [@alloc a]) [: 'a'; 'b'; 'c' :] in
      let ptr = (Slice.Imm.ptr [@mode l]) slice in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@mode l]) ptr : char)];
      [%expect {| a |}];
      let ptr : int Ptr.Imm.t = Ptr.Imm.reinterpret_type ptr in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@mode l]) ptr : int)];
      [%expect {| 97 |}]
    ;;

    let%expect_test ("reinterpret_kind" [@tags "no-js"]) =
      let n = Native_witness_kernel.am_on_native_exn #() in
      let%with #(_, slice) = (Alloc.Imm.with_bytes [@alloc a]) "hi" in
      let ptr =
        (Ptr.Imm.reinterpret_kind [@mode l]) n ((Slice.Imm.ptr [@mode l]) slice)
      in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@kind bits16] [@mode l]) ptr : i16)];
      [%expect {| 26984 |}];
      let ptr : u16 Ptr.Imm.t = (Ptr.Imm.reinterpret_kind [@mode l]) n ptr in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@kind bits16] [@mode l]) ptr : u16)];
      [%expect {| 26984 |}];
      let ptr = (Ptr.Imm.reinterpret_kind [@mode l]) n ptr in
      let ptr = (Ptr.Imm.advance [@kind bits8] [@mode l]) ptr ~by:#1L in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@kind bits8] [@mode l]) ptr : u8)];
      [%expect {| 105 |}]
    ;;

    let%expect_test ("can read void at any address without segfault" [@tags "no-js"]) =
      print_s
        [%sexp ((Ptr.Imm.unsafe_get [@kind void] [@mode l v]) (Ptr.Imm.null ()) : vnit)];
      [%expect {| () |}]
    ;;]

    let%expect_test "is_null" =
      Expect_test_helpers_base.require (Ptr.Imm.is_null (Ptr.Imm.null ()));
      let%with slice = Alloc.Imm.with_array [::] in
      let ptr = Slice.Imm.ptr slice in
      Expect_test_helpers_base.require (not (Ptr.Imm.is_null ptr));
      Expect_test_helpers_base.require
        (not (Ptr.Imm.is_null ((Ptr.Imm.advance [@mode local]) ptr ~by:#1L)))
    ;;

    [%%template
    let[@kind bits8] arr = [: #1s; #2s :]
    let[@kind bits16] arr = [: #1S; #2S :]
    let[@kind bits32] arr = [: #1l; #2l :]
    let[@kind bits64] arr = [: #1L; #2L :]
    let[@kind float32] arr = [: #1.s; #2.s :]
    let[@kind float64] arr = [: #1.; #2. :]
    let[@kind value_or_null] arr = [: 1; 2 :]
    let[@kind void] arr = ""
    let[@kind word] arr = [: #1n; #2n :]

    let[@kind k = void] with_arr_for_swap n f =
      let src = arr [@kind k] in
      Alloc.Imm.with_bytes src (fun #(_, slice) ->
        f (Ptr.Imm.reinterpret_kind n (Slice.Imm.ptr slice)))
    ;;

    let[@kind k = (base_or_null, bits8, bits16)] with_arr_for_swap () f =
      (Alloc.Imm.with_array [@kind k]) (arr [@kind k]) (fun slice ->
        f (Slice.Imm.ptr slice))
    ;;

    [@@@kind.default k = (base_or_null, bits8, bits16, void)]

    let print_first_two_arr_elts x () =
      let%with fst = (with_arr_for_swap [@kind k]) x in
      let snd = (Ptr.Imm.advance [@kind k]) fst ~by:#1L in
      print_s
        [%sexp
          [ ((Ptr.Imm.unsafe_get [@kind k]) fst : (elt[@kind k]))
          ; ((Ptr.Imm.unsafe_get [@kind k]) snd : (elt[@kind k]))
          ]]
    ;;]

    [%%template
    [@@@kind k = void]

    let%expect_test ("advance and unsafe_get" [@tags "no-js"]) =
      let n = Native_witness_kernel.am_on_native_exn #() in
      (print_first_two_arr_elts [@kind k]) n ();
      [%expect {| (() ()) |}]
    ;;]

    [%%template
    [@@@kind k = (base_or_null, bits8, bits16)]

    let%expect_test "advance and unsafe_get" =
      (print_first_two_arr_elts [@kind k]) () ();
      [%expect {| (1 2) |}]
    ;;]
  end
end

module Internal =
  Test [@kind value_or_null & bits64]
    (struct
      include Ptr

      module Imm = struct
        include Imm

        let create n p = Ext.Imm.create n p |> of_ext

        [%%template
        [@@@kind.default kp = tested_kinds]
        [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

        let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
          (Ox_kernel.Ptr.Imm.unsafe_get [@mode v]) t [@exclave_if_local l]
        ;;]
      end

      let create n p = Ext.create n p |> of_ext

      [%%template
      [@@@kind.default kp = tested_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
        (Ox_kernel.Ptr.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]

      [%%template
      [@@@kind.default kp = tested_kinds]

      let[@inline] unsafe_set (type a : kp mod external64) (t : a t @ local write) x =
        Ox_kernel.Ptr.unsafe_set t x
      ;;]
    end)
    (struct
      include Slice

      type ('a : any) addr = 'a Addr.t

      module Imm = struct
        include Imm

        type ('a : any) addr = 'a Addr.Imm.t
      end
    end)
    (Alloc.Val)

module%test [@tags "no-js"] _ = struct
  module Native = struct
    let n = Native_witness_kernel.am_on_native_exn #()
  end

  open Native

  module Ptr = struct
    include Ptr

    module Ext = struct
      include Ext

      let null () = null n

      [%%template
      [@@@kind.default kp = tested_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
        (Ox_kernel.Ptr.Ext.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]

      [%%template
      [@@@kind.default kp = tested_kinds]

      let[@inline] unsafe_set (type a : kp mod external64) (t : a t @ local write) x =
        Ox_kernel.Ptr.Ext.unsafe_set t x
      ;;]

      module Imm = struct
        include Imm

        let null () = null n

        [%%template
        [@@@kind.default kp = tested_kinds]
        [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

        let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
          (Ox_kernel.Ptr.Ext.Imm.unsafe_get [@mode v]) t [@exclave_if_local l]
        ;;]
      end
    end
  end

  module Alloc_ext = Alloc.Ext (Native)

  module _ =
    Test [@kind bits64]
      (Ptr.Ext)
      (struct
        include Slice.Ext

        type ('a : any) addr = 'a Addr.Ext.t

        module Imm = struct
          include Imm

          type ('a : any) addr = 'a Addr.Ext.Imm.t
        end
      end)
      (Alloc_ext)

  (* The following tests are relevant only to [Ptr]s, not to [Ptr.Ext]s *)

  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let%expect_test "of_ext" =
    let%with slice = (Alloc_ext.with_array [@kind word] [@alloc a]) [: #0n; #0n; #0n :] in
    let ptr = (Slice.Ext.ptr [@mode l]) slice in
    let fst = (Ptr.of_ext [@mode l]) ptr in
    Ptr.unsafe_set fst (-#1n);
    let snd = (Ptr.advance [@kind word] [@mode l]) fst ~by:#1L in
    Ptr.unsafe_set snd (-#2n);
    let trd = (Ptr.advance [@kind word] [@mode l]) fst ~by:#2L in
    Ptr.unsafe_set trd (-#3n);
    print_s
      [%sexp
        [ (Ptr.unsafe_get fst : isize)
        ; (Ptr.unsafe_get snd : isize)
        ; (Ptr.unsafe_get trd : isize)
        ]];
    [%expect {| (-1 -2 -3) |}]
  ;;

  let%expect_test "unsafe_modify of_ext" =
    let%with slice = (Alloc_ext.with_array [@alloc a]) [: 0; 0; 0 :] in
    let ptr = (Slice.Ext.ptr [@mode l]) slice in
    let fst = (Ptr.of_ext [@mode l]) ptr in
    Ptr.unsafe_modify fst (-1);
    let snd = (Ptr.advance [@mode l]) fst ~by:#1L in
    Ptr.unsafe_modify snd (-2);
    let trd = (Ptr.advance [@mode l]) fst ~by:#2L in
    Ptr.unsafe_modify trd (-3);
    print_s
      [%sexp
        [ (Ptr.unsafe_get fst : int)
        ; (Ptr.unsafe_get snd : int)
        ; (Ptr.unsafe_get trd : int)
        ]];
    [%expect {| (-1 -2 -3) |}]
  ;;

  let%expect_test "to_ext is [Some] for bigstring" =
    let bs = Base_bigstring.of_string "x" in
    (let%with.tilde gen = Ptr.with_bigstring bs in
     match (Ptr.to_ext [@mode local]) n gen with
     | T #(None, _) -> failwith "expected [Some _]"
     | T #(Some, ext) ->
       let ext = (Ptr.Ext.reinterpret_type [@kind bits8]) ext in
       print_s [%sexp ((Ptr.Ext.unsafe_get [@kind bits8] [@mode local]) ext : char#)];
       (Ptr.Ext.unsafe_set [@kind bits8]) ext #'y';
       ());
    [%expect {| x |}];
    print_s [%sexp (bs : Base_bigstring.t)];
    [%expect {| y |}]
  ;;

  let%expect_test "to_ext is [None] for GC-managed array" =
    let%with #{ ptr = gen; _ } =
      (Alloc.Val.with_array [@kind word] [@alloc a]) [: #1n :]
    in
    match (Ptr.to_ext [@mode l]) n gen with
    | T #(None, _) -> ()
    | T #(Some, _) -> failwith "expected [None]"
  ;;

  let%expect_test "to_ext is [Some] for null" =
    match (Ptr.to_ext [@mode l]) n (Ptr.null () : int ptr) with
    | T #(None, _) -> failwith "expected [Some _]"
    | T #(Some, _) -> ()
  ;;]

  module%test Imm = struct
    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read, immutable)]

    let%expect_test "of_ext" =
      let%with slice =
        (Alloc_ext.Imm.with_array [@kind word] [@alloc a]) [: #1n; #2n; #3n :]
      in
      let ptr = (Slice.Ext.Imm.ptr [@mode l]) slice in
      let fst = (Ptr.Imm.of_ext [@mode l]) ptr in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@mode v]) fst : isize)];
      [%expect {| 1 |}];
      let snd = (Ptr.Imm.advance [@kind word] [@mode l v]) fst ~by:#1L in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@mode v]) snd : isize)];
      [%expect {| 2 |}];
      let trd = (Ptr.Imm.advance [@kind word] [@mode l v]) fst ~by:#2L in
      print_s [%sexp ((Ptr.Imm.unsafe_get [@mode v]) trd : isize)];
      [%expect {| 3 |}]
    ;;

    let%expect_test "to_ext is [Some] for ext array" =
      let%with #{ ptr; _ } =
        (Alloc_ext.Imm.with_array [@kind word] [@alloc a]) [: #1n :]
      in
      let gen = (Ptr.Imm.of_ext [@mode l v] [@alert "-offheap_generic"]) ptr in
      (match (Ptr.Imm.to_ext [@mode l v]) n gen with
       | T #(None, _) -> failwith "expected [Some _]"
       | T #(Some, ext) ->
         print_s [%sexp ((Ptr.Ext.Imm.unsafe_get [@kind word] [@mode l v]) ext : isize)]);
      [%expect {| 1 |}]
    ;;

    let%expect_test "to_ext is [None] for GC-managed array" =
      let%with #{ ptr = gen; _ } =
        (Alloc.Val.Imm.with_array [@kind word] [@alloc a]) [: #1n :]
      in
      match (Ptr.Imm.to_ext [@mode l v]) n gen with
      | T #(None, _) -> ()
      | T #(Some, _) -> failwith "expected [None]"
    ;;

    let%expect_test "to_ext is [Some] for null" =
      match (Ptr.Imm.to_ext [@mode l v]) n (Ptr.Imm.null () : int ptr_imm) with
      | T #(None, _) -> failwith "expected [Some _]"
      | T #(Some, _) -> ()
    ;;]
  end
end

(* The following tests are relevant only to [Ptr]s, not to [Ptr.Ext]s *)

[%%template
[@@@alloc a @ l = (heap_global, stack_local)]

let%expect_test "of_idx" =
  let arr : _ Alloc.pair# array @ l =
    [| #{ fst = 0; snd = 1 }; #{ fst = 2; snd = 3 } |]
  in
  let ptr =
    (Ptr.of_idx [@mode l])
      arr
      (.idx_mut(Stdlib_stable.Idx_mut.unsafe_create_into_array 1).#snd)
  in
  print_s [%sexp (Ptr.unsafe_get ptr : int)];
  [%expect {| 3 |}];
  Ptr.unsafe_set ptr 4;
  print_s [%sexp (Ptr.unsafe_get ptr : int)];
  [%expect {| 4 |}]
;;

let%expect_test ("reinterpret_value" [@tags "no-js"]) =
  let n = Native_witness_kernel.am_on_native_exn #() in
  let arr : (_ Alloc.pair#[@kind bits64]) array @ l =
    [| #{ fst = #0L; snd = #1L }; #{ fst = #2L; snd = #3L } |]
  in
  (* Use reinterpret_value to get a pointer to the first array element *)
  let ptr = (Ptr.reinterpret_value [@mode l]) n arr in
  print_s [%sexp (Ptr.unsafe_get ptr : (i64 Alloc.pair#[@kind bits64]))];
  [%expect {| ((fst 0) (snd 1)) |}];
  Ptr.unsafe_set ptr #{ fst = #4L; snd = #5L };
  (* Use reinterpret_value to get a pointer to the first pair element *)
  let ptr = (Ptr.reinterpret_value [@mode l]) n arr in
  print_s [%sexp (Ptr.unsafe_get ptr : i64)];
  [%expect {| 4 |}];
  let ptr = (Ptr.advance [@kind bits64] [@mode l]) ptr ~by:#1L in
  print_s [%sexp (Ptr.unsafe_get ptr : i64)];
  [%expect {| 5 |}]
;;]

module%test Of_value = struct
  [%%template
  [@@@kind.default k = (bits64 & bits64, value)]

  type ('a : k) one_box = { mutable x : 'a } [@@deriving sexp_of ~stackify ~unboxed]

  let boxed_one_box
    : unit -> ((('a : k) one_box[@kind k]), (('a : k) one_box#[@kind k])) Boxed.t
    =
    fun () -> Obj.magic #()
  ;;]

  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  (* JSOO has some special-casing around one-element blocks: test them thoroughly here *)
  let%expect_test "of_box: one-element record" =
    let box @ l = { x = 42 } in
    let ptr : int one_box# ptr = (Ptr.of_box [@mode l]) (boxed_one_box ()) box in
    print_s ([%sexp (Ptr.unsafe_get ptr : int one_box#)] [@alloc a]);
    [%expect {| ((x 42)) |}];
    let ptr : int ptr = (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#x)) in
    print_s ([%sexp (Ptr.unsafe_get ptr : int)] [@alloc a]);
    [%expect {| 42 |}]
  ;;

  let%expect_test "of_box: nest one-element unboxed record" =
    let box @ l = { x = #{ x = 42 } } in
    let ptr : int one_box# one_box# ptr = (Ptr.of_box [@mode l]) (boxed_one_box ()) box in
    print_s ([%sexp (Ptr.unsafe_get ptr : int one_box# one_box#)] [@alloc a]);
    [%expect {| ((x ((x 42)))) |}];
    let ptr : int one_box# ptr =
      (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#x))
    in
    print_s ([%sexp (Ptr.unsafe_get ptr : int one_box#)] [@alloc a]);
    [%expect {| ((x 42)) |}];
    let ptr : int ptr = (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#x)) in
    print_s ([%sexp (Ptr.unsafe_get ptr : int)] [@alloc a]);
    [%expect {| 42 |}]
  ;;

  let%expect_test "of_box: nest one-element boxed record" =
    let box @ l = { x = { x = 42 } } in
    let ptr : int one_box one_box# ptr = (Ptr.of_box [@mode l]) (boxed_one_box ()) box in
    print_s ([%sexp (Ptr.unsafe_get ptr : int one_box one_box#)] [@alloc a]);
    [%expect {| ((x ((x 42)))) |}];
    let ptr : int one_box ptr =
      (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#x))
    in
    print_s ([%sexp (Ptr.unsafe_get ptr : int one_box)] [@alloc a]);
    [%expect {| ((x 42)) |}]
  ;;

  let%expect_test "of_box: unboxed pair in one-element box" =
    let box : ((i64 Alloc.mut_pair#[@kind bits64]) one_box[@kind bits64 & bits64]) @ l =
      { x = #{ fst = #42L; snd = #43L } }
    in
    let ptr : ((i64 Alloc.mut_pair#[@kind bits64]) one_box#[@kind bits64 & bits64]) ptr =
      (Ptr.of_box [@mode l]) ((boxed_one_box [@kind bits64 & bits64]) ()) box
    in
    print_s
      ([%sexp
         (Ptr.unsafe_get ptr
          : ((i64 Alloc.mut_pair#[@kind bits64]) one_box#[@kind bits64 & bits64]))]
      [@alloc a]);
    [%expect {| ((x ((fst 42) (snd 43)))) |}];
    let ptr = (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#x)) in
    print_s
      ([%sexp (Ptr.unsafe_get ptr : (i64 Alloc.mut_pair#[@kind bits64]))] [@alloc a]);
    [%expect {| ((fst 42) (snd 43)) |}];
    let ptr_fst = (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#fst)) in
    print_s ([%sexp (Ptr.unsafe_get ptr_fst : i64)] [@alloc a]);
    [%expect {| 42 |}];
    let ptr_snd = (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#snd)) in
    print_s ([%sexp (Ptr.unsafe_get ptr_snd : i64)] [@alloc a]);
    [%expect {| 43 |}]
  ;;

  let%expect_test "of_box: boxed pair in one-element box" =
    let box : (i64 Alloc.mut_pair[@kind bits64]) one_box @ l =
      { x = { fst = #42L; snd = #43L } }
    in
    let ptr : (i64 Alloc.mut_pair[@kind bits64]) one_box# ptr =
      (Ptr.of_box [@mode l]) (boxed_one_box ()) box
    in
    print_s
      ([%sexp (Ptr.unsafe_get ptr : (i64 Alloc.mut_pair[@kind bits64]) one_box#)]
      [@alloc a]);
    [%expect {| ((x ((fst 42) (snd 43)))) |}];
    let ptr = (Ptr.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_mut(idx).#x)) in
    print_s ([%sexp (Ptr.unsafe_get ptr : (i64 Alloc.mut_pair[@kind bits64]))] [@alloc a]);
    [%expect {| ((fst 42) (snd 43)) |}]
  ;;]
end

[%%template
[@@@kind k = void]

let%expect_test ("advance and unsafe_modify" [@tags "no-js"]) =
  let n = Native_witness_kernel.am_on_native_exn #() in
  (Internal.swap_and_print_first_two_arr_elts_via_set [@kind k])
    n
    ~unsafe_set:Ptr.unsafe_modify;
  [%expect
    {|
    (() ())
    (() ())
    |}]
;;]

[%%template
[@@@kind k = (base_or_null, value_or_null mod external64, bits8, bits16)]

let%expect_test "advance and unsafe_modify" =
  (Internal.swap_and_print_first_two_arr_elts_via_set [@kind k or value_or_null])
    ()
    ~unsafe_set:Ptr.unsafe_modify;
  [%expect
    {|
    (1 2)
    (2 1)
    |}]
;;]

[%%template
[@@@kind k = void]

let%expect_test ("unsafe_swap_modify" [@tags "no-js"]) =
  let n = Native_witness_kernel.am_on_native_exn #() in
  (Internal.swap_and_print_first_two_arr_elts_via_swap [@kind k])
    n
    ~swap:(Ptr.unsafe_swap_modify [@kind k]);
  [%expect
    {|
    (() ())
    (() ())
    |}]
;;]

[%%template
[@@@kind k = (base_or_null, value_or_null mod external64, bits8, bits16)]

let%expect_test "unsafe_swap_modify" =
  (Internal.swap_and_print_first_two_arr_elts_via_swap [@kind k or value_or_null])
    ()
    ~swap:(Ptr.unsafe_swap_modify [@kind k]);
  [%expect
    {|
    (1 2)
    (2 1)
    |}]
;;]

(* Test some JSOO-specific edge-cases *)

[%%template
let%expect_test ("advancing an unadvanceable pointer" [@tags "js-only"]) =
  let ptr = Ptr.of_box ((Alloc.boxed_pair [@kind bits64]) ()) { fst = #0L; snd = #1L } in
  let pair = Ptr.unsafe_get ptr in
  print_s [%sexp (pair : (i64 Alloc.pair#[@kind bits64]))];
  [%expect {| ((fst 0) (snd 1)) |}];
  (* Advancing an unadvanceable pointer does not raise *)
  let ptr = (Ptr.advance [@kind bits64 & bits64]) ptr ~by:#1L in
  [%expect {| |}];
  (* But reading from the result does *)
  Expect_test_helpers_base.require_does_raise (fun () ->
    let pair : (_ Alloc.pair#[@kind bits64]) = Ptr.unsafe_get ptr in
    print_s [%sexp (pair : (i64 Alloc.pair#[@kind bits64]))];
    ());
  [%expect
    {|
    (Invalid_argument
     "caml_get_idx_bytecode: attempted to read from an invalid index")
    |}];
  Expect_test_helpers_base.require_does_raise (fun () ->
    Ptr.unsafe_set ptr #{ fst = #2L; snd = #3L });
  [%expect
    {|
    (Invalid_argument
     "caml_set_idx_bytecode: attempted to write to an invalid index")
    |}]
;;

let%expect_test ("manipulating a null pointer" [@tags "js-only"]) =
  let ptr = Ptr.null () in
  (* Reading from a null pointer raises *)
  Expect_test_helpers_base.require_does_raise (fun () ->
    let i : int = Ptr.unsafe_get ptr in
    print_s [%sexp (i : int)];
    ());
  [%expect
    {|
    (Invalid_argument
     "caml_get_idx_bytecode: attempted to read from an invalid index")
    |}];
  Expect_test_helpers_base.require_does_raise (fun () -> Ptr.unsafe_set ptr 5);
  [%expect
    {|
    (Invalid_argument
     "caml_set_idx_bytecode: attempted to write to an invalid index")
    |}];
  (* Advancing a null pointer does not raise *)
  let ptr = Ptr.advance ptr ~by:#1L in
  [%expect {| |}];
  (* But reading from the result does *)
  Expect_test_helpers_base.require_does_raise (fun () ->
    let i : int = Ptr.unsafe_get ptr in
    print_s [%sexp (i : int)];
    ());
  [%expect
    {|
    (Invalid_argument
     "caml_get_idx_bytecode: attempted to read from an invalid index")
    |}];
  Expect_test_helpers_base.require_does_raise (fun () -> Ptr.unsafe_set ptr 5);
  [%expect
    {|
    (Invalid_argument
     "caml_set_idx_bytecode: attempted to write to an invalid index")
    |}];
  (* Deepening a null pointer does not raise either: it produces another invalid pointer *)
  let ptr : (i64 Alloc.pair#[@kind bits64]) ptr = Ptr.null () in
  let ptr = Ptr.deepen ptr ~f:(fun idx -> (.idx_mut(idx).#fst)) in
  [%expect {| |}];
  (* But reading from the result does *)
  Expect_test_helpers_base.require_does_raise (fun () ->
    let i : i64 = Ptr.unsafe_get ptr in
    print_s [%sexp (i : i64)];
    ());
  [%expect
    {|
    (Invalid_argument
     "caml_get_idx_bytecode: attempted to read from an invalid index")
    |}];
  Expect_test_helpers_base.require_does_raise (fun () -> Ptr.unsafe_set ptr #5L);
  [%expect
    {|
    (Invalid_argument
     "caml_set_idx_bytecode: attempted to write to an invalid index")
    |}];
  (* Illegally deepening a bigstring pointer has the same behavior *)
  (let%with.tilde ptr = Ptr.with_bigstring (Base_bigstring.of_string "abc") in
   let ptr : i64 ptr =
     (* Use [Obj.magic] because [Ptr.reinterpret_kind] is native-only *)
     (Obj.magic ptr : (i64 Alloc.pair#[@kind bits64]) ptr)
     |> (Ptr.deepen [@mode local]) ~f:(fun idx -> (.idx_mut(idx).#fst))
   in
   [%expect {| |}];
   Expect_test_helpers_base.require_does_raise (fun () ->
     let i : i64 = Ptr.unsafe_get ptr in
     print_s [%sexp (i : i64)];
     ());
   [%expect
     {|
     (Invalid_argument
      "caml_get_idx_bytecode: attempted to read from an invalid index")
     |}])
  [@nontail]
;;]

module%test Imm = struct
  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]
  [@@@mode v = (read_write, read, write, immutable)]

  let%expect_test "of_idx" =
    let pair : (_ Alloc.pair# Alloc.pair[@kind value & value]) =
      { fst = #{ fst = 0; snd = 1 }; snd = #{ fst = 2; snd = 3 } }
    in
    let ptr = (Ptr.Imm.of_idx [@mode l v]) pair (.snd.#fst) in
    print_s [%sexp ((Ptr.Imm.unsafe_get [@mode v]) ptr : int)];
    [%expect {| 2 |}]
  ;;

  let%expect_test ("reinterpret_value" [@tags "no-js"]) =
    let n = Native_witness_kernel.am_on_native_exn #() in
    let arr : (_ Alloc.pair#[@kind bits64]) array @ l =
      [| #{ fst = #0L; snd = #1L }; #{ fst = #2L; snd = #3L } |]
    in
    (* Use reinterpret_value to get a pointer to the first array element *)
    let ptr = (Ptr.Imm.reinterpret_value [@mode l]) n arr in
    print_s [%sexp (Ptr.Imm.unsafe_get ptr : (i64 Alloc.pair#[@kind bits64]))];
    [%expect {| ((fst 0) (snd 1)) |}];
    (* Use reinterpret_value to get a pointer to the first pair element *)
    let ptr = (Ptr.Imm.reinterpret_value [@mode l]) n arr in
    print_s [%sexp (Ptr.Imm.unsafe_get ptr : i64)];
    [%expect {| 0 |}];
    let ptr = (Ptr.Imm.advance [@kind bits64] [@mode l]) ptr ~by:#1L in
    print_s [%sexp (Ptr.Imm.unsafe_get ptr : i64)];
    [%expect {| 1 |}]
  ;;]

  module%test Of_value = struct
    [%%template
    [@@@kind.default k = (bits64 & bits64, value)]

    type ('a : k) one_box = { x : 'a } [@@deriving sexp_of ~stackify ~unboxed]

    let boxed_one_box
      : unit -> ((('a : k) one_box[@kind k]), (('a : k) one_box#[@kind k])) Boxed.t
      =
      fun () -> Obj.magic #()
    ;;]

    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]

    (* JSOO has some special-casing around one-element blocks: test them thoroughly here *)
    let%expect_test "of_box: one-element record" =
      let box @ l = { x = 42 } in
      let ptr : int one_box# ptr_imm =
        (Ptr.Imm.of_box [@mode l]) (boxed_one_box ()) box
      in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr : int one_box#)] [@alloc a]);
      [%expect {| ((x 42)) |}];
      let ptr : int ptr_imm =
        (Ptr.Imm.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_imm(idx).#x))
      in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr : int)] [@alloc a]);
      [%expect {| 42 |}]
    ;;

    let%expect_test "of_box: nest one-element unboxed record" =
      let box @ l = { x = #{ x = 42 } } in
      let ptr : int one_box# one_box# ptr_imm =
        (Ptr.Imm.of_box [@mode l]) (boxed_one_box ()) box
      in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr : int one_box# one_box#)] [@alloc a]);
      [%expect {| ((x ((x 42)))) |}];
      let ptr : int one_box# ptr_imm =
        (Ptr.Imm.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_imm(idx).#x))
      in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr : int one_box#)] [@alloc a]);
      [%expect {| ((x 42)) |}];
      let ptr : int ptr_imm =
        (Ptr.Imm.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_imm(idx).#x))
      in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr : int)] [@alloc a]);
      [%expect {| 42 |}]
    ;;

    let%expect_test "of_box: nest one-element boxed record" =
      let box @ l = { x = { x = 42 } } in
      let ptr : int one_box one_box# ptr_imm =
        (Ptr.Imm.of_box [@mode l]) (boxed_one_box ()) box
      in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr : int one_box one_box#)] [@alloc a]);
      [%expect {| ((x ((x 42)))) |}];
      let ptr : int one_box ptr_imm =
        (Ptr.Imm.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_imm(idx).#x))
      in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr : int one_box)] [@alloc a]);
      [%expect {| ((x 42)) |}]
    ;;

    let%expect_test "of_box: unboxed pair in one-element box" =
      let box : ((i64 Alloc.pair#[@kind bits64]) one_box[@kind bits64 & bits64]) @ l =
        { x = #{ fst = #42L; snd = #43L } }
      in
      let ptr : ((i64 Alloc.pair#[@kind bits64]) one_box#[@kind bits64 & bits64]) ptr_imm =
        (Ptr.Imm.of_box [@mode l]) ((boxed_one_box [@kind bits64 & bits64]) ()) box
      in
      print_s
        ([%sexp
           (Ptr.Imm.unsafe_get ptr
            : ((i64 Alloc.pair#[@kind bits64]) one_box#[@kind bits64 & bits64]))]
        [@alloc a]);
      [%expect {| ((x ((fst 42) (snd 43)))) |}];
      let ptr = (Ptr.Imm.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_imm(idx).#x)) in
      print_s
        ([%sexp (Ptr.Imm.unsafe_get ptr : (i64 Alloc.pair#[@kind bits64]))] [@alloc a]);
      [%expect {| ((fst 42) (snd 43)) |}];
      let ptr_fst = (Ptr.Imm.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_imm(idx).#fst)) in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr_fst : i64)] [@alloc a]);
      [%expect {| 42 |}];
      let ptr_snd = (Ptr.Imm.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_imm(idx).#snd)) in
      print_s ([%sexp (Ptr.Imm.unsafe_get ptr_snd : i64)] [@alloc a]);
      [%expect {| 43 |}]
    ;;

    let%expect_test "of_box: boxed pair in one-element box" =
      let box : (i64 Alloc.pair[@kind bits64]) one_box @ l =
        { x = { fst = #42L; snd = #43L } }
      in
      let ptr : (i64 Alloc.pair[@kind bits64]) one_box# ptr_imm =
        (Ptr.Imm.of_box [@mode l]) (boxed_one_box ()) box
      in
      print_s
        ([%sexp (Ptr.Imm.unsafe_get ptr : (i64 Alloc.pair[@kind bits64]) one_box#)]
        [@alloc a]);
      [%expect {| ((x ((fst 42) (snd 43)))) |}];
      let ptr = (Ptr.Imm.deepen [@mode l]) ptr ~f:(fun idx -> (.idx_imm(idx).#x)) in
      print_s
        ([%sexp (Ptr.Imm.unsafe_get ptr : (i64 Alloc.pair[@kind bits64]))] [@alloc a]);
      [%expect {| ((fst 42) (snd 43)) |}]
    ;;]
  end
end]
