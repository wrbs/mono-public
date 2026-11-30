open! Base
open! Ox_kernel
open Stdio

[%%template
[@@@kind_set.define tested_kinds = (base_or_null, bits8, bits16, void, bits64 & bits64)]

let sexp_of_char_u c = c |> Stdlib_stable.Char_u.to_char |> [%sexp_of: char]

type ('a : bits64) ref = 'a Alloc.ref [@@deriving sexp_of ~stackify]

module type%template
  [@kind k = (value_or_null & bits64, bits64)]
  [@mode (v, v') = ((read_write, read), (immutable, write))]
  Ptr_s = sig
  include Ox_kernel.Ptr.S [@kind k] [@mode v]

  (* Abstracts over whether [null] is currently available (always available for generic
     [ptr]s and available on native only for external [ptr]s). *)
  val null : ('a : any). unit -> 'a t [@@zero_alloc]

  (* External and generic addrs expose that they use different [[@@layout_poly]]
     [get]/[set] primitives, so to abstract over the two we accept kind-templated bindings
     instead. *)
  [%%template:
  [@@@kind.default kp = tested_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read, v, v')]

  val unsafe_get : ('a : kp). 'a t @ l v -> 'a @ l v [@@zero_alloc]]
end

(* Extend [Addr] with a version of [of_void] that abstracts over whether [of_void] is
   currently available (always available for generic [addr]s and available on native only
   for external [addr]s) *)
module type%template
  [@kind k = (value_or_null & bits64, bits64)]
  [@mode (v, v') = ((read_write, read), (immutable, write))]
  Addr = sig
  include Ox_kernel.Addr.S [@kind k] [@mode v]

  [%%template:
  [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

  val of_void : ('a : void). 'a @ l v -> 'a t @ l v]

  [%%template:
  [@@@kind.default kp = tested_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read, v, v')]

  val get : ('a : kp). 'a t @ l v -> 'a @ l v [@@zero_alloc]]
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
    (Addr : sig
       include
         Addr
         [@kind k] [@mode read_write]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
          and type ('a : any) ptr := 'a Ptr.t

       module Imm :
         Addr
         [@kind k] [@mode immutable]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t
          and type ('a : any) ptr := 'a Ptr.Imm.t

       include
         Ox_kernel.Addr.Mut
         with type ('a : any) imm := 'a Imm.t
          and type ('a : any) t := 'a t

       [%%template:
       [@@@kind.default kp = tested_kinds]

       val set : ('a : kp mod external64). 'a t @ local write -> 'a -> unit [@@zero_alloc]]
     end)
    (Slice : sig
       include
         Ox_kernel.Slice.S
         [@kind k] [@mode read_write]
         with type ('a : any) ptr := 'a Ptr.t
          and type ('a : any) addr := 'a Addr.t

       module Imm :
         Ox_kernel.Slice.S
         [@kind k] [@mode immutable]
         with type ('a : any) ptr := 'a Ptr.Imm.t
          and type ('a : any) addr := 'a Addr.Imm.t
     end)
    (Alloc : Alloc.S_with_imm
             with type ('a : any) t := 'a Slice.t
              and type ('a : any) Imm.t := 'a Slice.Imm.t) =
struct
  (* Note that we don't test [_ Addr.t @ read] as thoroughly as other modes, but do
     exercise it in the [of_imm] test below. *)
  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let%expect_test "of_ref" =
    let%with #(ref, slice) = (Alloc.with_ref [@alloc a]) #23L in
    let addr = (Slice.addr_at [@kind bits64] [@mode l]) slice #0L in
    print_s [%sexp ((Addr.get [@kind bits64] [@mode l]) addr : i64)];
    [%expect {| 23 |}];
    (Addr.set [@kind bits64]) addr #42L;
    (* NB: This sexp _must_ be stack allocated, because [buf] will be cleaned up after the
       callback finishes. Our [@ global] access to it in the [a = heap] case is unsafe in
       this sense and for testing purposes only; see the comment in [alloc_intf.ml] *)
    print_s ([%sexp (ref : i64 ref)] [@alloc stack]);
    [%expect {| 42 |}]
  ;;

  let%expect_test "unsafe_of_ptr" =
    let%with slice = (Alloc.with_array [@kind bits8] [@alloc a]) [: #'\xDE'; #'\xAD' :] in
    let fst = (Slice.addr_at [@kind bits8] [@mode l]) slice #0L in
    let snd = (Slice.addr_at [@kind bits8] [@mode l]) slice #1L in
    print_s
      [%sexp
        [ ((Addr.get [@kind bits8] [@mode l]) fst : char#)
        ; ((Addr.get [@kind bits8] [@mode l]) snd : char#)
        ]];
    [%expect {| ("\222" "\173") |}];
    (Addr.set [@kind bits8]) fst #'\xBE';
    (Addr.set [@kind bits8]) snd #'\xEF';
    print_s
      [%sexp
        [ ((Addr.get [@kind bits8] [@mode l]) fst : char#)
        ; ((Addr.get [@kind bits8] [@mode l]) snd : char#)
        ]];
    [%expect {| ("\190" "\239") |}]
  ;;

  let%expect_test "deepen" =
    let%with #(fst, _) = (Alloc.with_pair [@kind bits64] [@alloc a]) ~fst:#3L ~snd:#2L in
    let%with #(snd, _) = (Alloc.with_pair [@kind bits64] [@alloc a]) ~fst:#1L ~snd:#0L in
    let%with #(_, slice) =
      (Alloc.with_pair [@kind bits64 & bits64] [@alloc a]) ~fst ~snd
    in
    let addr = slice |> (Slice.ptr [@mode l]) |> Addr.unsafe_of_ptr in
    let addr = (Addr.deepen [@mode l]) addr ~f:(fun idx -> (.idx_mut(idx).#snd)) in
    print_s [%sexp ((Addr.get [@kind bits64] [@mode l]) addr : i64)];
    [%expect {| 2 |}];
    (Addr.set [@kind bits64]) addr (-#1L);
    print_s [%sexp ((Addr.get [@kind bits64] [@mode l]) addr : i64)];
    [%expect {| -1 |}]
  ;;

  (* This use of [Ptr.reinterpret_type] has different behavior on JSOO *)
  let%expect_test ("to_ptr" [@tags "no-js"]) =
    let n = Native_witness_kernel.am_on_native_exn #() in
    let%with slice = (Alloc.with_array [@kind bits32] [@alloc a]) [: #0xdeadbeefl :] in
    let addr = (Slice.addr_at [@kind bits32] [@mode l]) slice #0L in
    let fst : i16 Ptr.t = (Ptr.reinterpret_kind [@mode l]) n (Addr.to_ptr addr) in
    let snd = (Ptr.advance [@kind bits16] [@mode l]) fst ~by:#1L in
    let tmp = (Ptr.unsafe_get [@kind bits16] [@mode l]) fst in
    (Ptr.unsafe_set [@kind bits16]) fst ((Ptr.unsafe_get [@kind bits16] [@mode l]) snd);
    (Ptr.unsafe_set [@kind bits16]) snd tmp;
    print_s [%sexp ((Addr.get [@kind bits32] [@mode l]) addr : I32.Hex_unsigned.t)];
    [%expect {| 0xbeefdead |}]
  ;;

  let%expect_test "of_imm" =
    let%with slice = (Alloc.Imm.with_array [@kind word] [@alloc a]) [: #4n; #8n :] in
    print_s
      [%sexp
        ((Addr.get [@kind word] [@mode l read])
           ((Addr.of_imm [@mode l])
              ((Slice.Imm.addr_at [@kind word] [@mode l]) slice #0L))
         : isize)];
    [%expect {| 4 |}];
    print_s
      [%sexp
        ((Addr.get [@kind word] [@mode l read])
           ((Addr.of_imm [@mode l])
              ((Slice.Imm.addr_at [@kind word] [@mode l]) slice #1L))
         : isize)];
    [%expect {| 8 |}]
  ;;

  let%expect_test ("can read and write void at any address without segfault"
    [@tags "no-js"])
    =
    let addr = Ptr.null () |> Addr.unsafe_of_ptr in
    print_s [%sexp ((Addr.get [@kind void] [@mode l]) addr : vnit)];
    [%expect {| () |}];
    (Addr.set [@kind void]) addr #();
    print_s [%sexp ((Addr.get [@kind void] [@mode l]) addr : vnit)];
    [%expect {| () |}]
  ;;

  let%expect_test "compare" =
    let%with slice_a = (Alloc.with_array [@alloc a]) [: 1 :] in
    (let%with slice_b = (Alloc.with_array [@alloc a]) [: 2 :] in
     let addr_a = (Slice.addr_at [@mode l]) slice_a #0L in
     let addr_b = (Slice.addr_at [@mode l]) slice_b #0L in
     Expect_test_helpers_base.require
       (([%compare: int Addr.t] [@mode l]) addr_a addr_b < 0);
     Addr.set addr_a 2;
     Expect_test_helpers_base.require
       (([%compare: int Addr.t] [@mode l]) addr_a addr_b = 0);
     Addr.set addr_b 1;
     Expect_test_helpers_base.require
       (([%compare: int Addr.t] [@mode l]) addr_a addr_b > 0))
    [@nontail]
  ;;

  let%expect_test "equal" =
    let%with slice_a = (Alloc.with_array [@alloc a]) [: 3 :] in
    (let%with slice_b = (Alloc.with_array [@alloc a]) [: 4 :] in
     let addr_a = (Slice.addr_at [@mode l]) slice_a #0L in
     let addr_b = (Slice.addr_at [@mode l]) slice_b #0L in
     Expect_test_helpers_base.require
       (([%equal: int Addr.t] [@mode l]) addr_a addr_b |> not);
     Addr.set addr_a 4;
     Expect_test_helpers_base.require (([%equal: int Addr.t] [@mode l]) addr_a addr_b);
     Addr.set addr_b 3;
     Expect_test_helpers_base.require
       (([%equal: int Addr.t] [@mode l]) addr_a addr_b |> not))
    [@nontail]
  ;;

  let%expect_test "sexp_of" =
    let%with #(_, slice) = (Alloc.with_ref [@alloc a]) #72L in
    print_s
      ([%sexp
         ((Slice.addr_at [@kind bits64] [@mode l]) slice #0L : (i64 Addr.t[@kind bits64]))]
      [@alloc a]);
    [%expect {| 72 |}]
  ;;]

  (* Unlike [set], [swap] does not accept [local] addrs, so this test is not templated
     over allocators like the tests above. *)
  let%expect_test "swap" =
    let%with slice = (Alloc.with_array [@kind bits8]) [: #'\xDE'; #'\xAD' :] in
    let fst = (Slice.addr_at [@kind bits8]) slice #0L in
    let snd = (Slice.addr_at [@kind bits8]) slice #1L in
    print_s
      [%sexp
        [ ((Addr.get [@kind bits8]) fst : char#); ((Addr.get [@kind bits8]) snd : char#) ]];
    [%expect {| ("\222" "\173") |}];
    (Addr.swap [@kind bits8]) fst snd;
    print_s
      [%sexp
        [ ((Addr.get [@kind bits8]) fst : char#); ((Addr.get [@kind bits8]) snd : char#) ]];
    [%expect {| ("\173" "\222") |}]
  ;;

  module%test Imm = struct
    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read, write, immutable)]

    let%expect_test "unsafe_of_ptr" =
      let%with slice =
        (Alloc.Imm.with_array [@kind bits32] [@alloc a]) [: #15l; #16l :]
      in
      let ptr = (Slice.Imm.ptr [@mode l]) slice in
      print_s
        [%sexp
          ((Addr.Imm.get [@kind bits32] [@mode l v])
             ((Addr.Imm.unsafe_of_ptr [@mode v]) ptr)
           : i32)];
      [%expect {| 15 |}];
      let ptr = (Ptr.Imm.advance [@kind bits32] [@mode l v]) ptr ~by:#1L in
      print_s
        [%sexp
          ((Addr.Imm.get [@kind bits32] [@mode l v])
             ((Addr.Imm.unsafe_of_ptr [@mode v]) ptr)
           : i32)];
      [%expect {| 16 |}]
    ;;

    let%expect_test "deepen" =
      let%with #(fst, _) =
        (Alloc.Imm.with_pair [@kind bits64] [@alloc a]) ~fst:#3L ~snd:#2L
      in
      let%with #(snd, _) =
        (Alloc.Imm.with_pair [@kind bits64] [@alloc a]) ~fst:#1L ~snd:#0L
      in
      let%with #(_, slice) =
        (Alloc.Imm.with_pair [@kind bits64 & bits64] [@alloc a]) ~fst ~snd
      in
      let addr =
        slice
        |> (Slice.Imm.ptr [@mode l v])
        |> (Ptr.Imm.advance [@kind bits64 & bits64] [@mode l v]) ~by:#1L
        |> (Addr.Imm.unsafe_of_ptr [@mode v])
      in
      let addr =
        (Addr.Imm.deepen [@mode l v]) addr ~f:(fun idx -> (.idx_imm(idx).#snd))
      in
      print_s [%sexp ((Addr.Imm.get [@kind bits64] [@mode l v]) addr : i64)];
      [%expect {| 0 |}]
    ;;

    let%expect_test "to_ptr" =
      let%with slice =
        (Alloc.Imm.with_array [@kind bits64] [@alloc a]) [: #23L; #42L :]
      in
      print_s
        [%sexp
          ((Ptr.Imm.unsafe_get [@kind bits64] [@mode l v])
             ((Addr.Imm.to_ptr [@mode v])
                ((Slice.Imm.addr_at [@kind bits64] [@mode l v]) slice #0L))
           : i64)];
      [%expect {| 23 |}];
      print_s
        [%sexp
          ((Ptr.Imm.unsafe_get [@kind bits64] [@mode l v])
             ((Addr.Imm.to_ptr [@mode v])
                ((Slice.Imm.addr_at [@kind bits64] [@mode l v]) slice #1L))
           : i64)];
      [%expect {| 42 |}]
    ;;

    let%expect_test ("can read void at any address without segfault" [@tags "no-js"]) =
      print_s
        [%sexp
          ((Addr.Imm.get [@kind void] [@mode l v])
             (Ptr.Imm.null () |> Addr.Imm.unsafe_of_ptr)
           : vnit)];
      [%expect {| () |}]
    ;;]

    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read)]

    let%expect_test "compare" =
      let%with slice = (Alloc.Imm.with_array [@kind bits32] [@alloc a]) [: #1l; #2l :] in
      let fst = (Slice.Imm.addr_at [@kind bits32] [@mode l v]) slice #0L in
      let snd = (Slice.Imm.addr_at [@kind bits32] [@mode l v]) slice #1L in
      let compare =
        (Addr.Imm.compare [@kind bits32] [@mode l v]) [%eta2 I32.compare [@mode l]]
      in
      Expect_test_helpers_base.require (compare fst snd < 0);
      Expect_test_helpers_base.require (compare snd fst > 0);
      Expect_test_helpers_base.require (compare fst fst = 0);
      Expect_test_helpers_base.require (compare snd snd = 0)
    ;;

    let%expect_test "equal" =
      let%with slice = (Alloc.Imm.with_array [@kind bits64] [@alloc a]) [: #3L; #4L :] in
      let fst = (Slice.Imm.addr_at [@kind bits64] [@mode l v]) slice #0L in
      let snd = (Slice.Imm.addr_at [@kind bits64] [@mode l v]) slice #1L in
      let equal =
        (Addr.Imm.equal [@kind bits64] [@mode l v]) [%eta2 I64.equal [@mode l]]
      in
      Expect_test_helpers_base.require (not (equal fst snd));
      Expect_test_helpers_base.require (not (equal snd fst));
      Expect_test_helpers_base.require (equal fst fst);
      Expect_test_helpers_base.require (equal snd snd)
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read)]
    [@@@alloc.default a @ l = (heap @ global, stack @ local)]

    let%expect_test "sexp_of" =
      let%with slice = (Alloc.Imm.with_array [@kind word] [@alloc a]) [: #2332n :] in
      (Slice.Imm.addr_at [@kind word] [@mode l v]) slice #0L
      |> (Addr.Imm.sexp_of_t [@kind word] [@mode v] [@alloc a]) (fun i ->
        (Isize.sexp_of_t [@alloc a]) i [@exclave_if_stack a])
      |> print_s;
      [%expect {| 2332 |}]
    ;;]
  end
end

(* Kind-templated wrappers around the layout-polymorphic getters/setters, which cannot be
   passed to [Test] directly. *)
module Ptr_for_test = struct
  include Ptr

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

  [%%template
  [@@@kind.default kp = tested_kinds]

  let[@inline] set (type a : kp mod external64) (t : a t @ local write) x =
    Ox_kernel.Addr.set t x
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

  module Addr = struct
    include Addr

    module Ext = struct
      include Ext

      [%%template
      [@@@mode.default l = (global, local), v = (read_write, read, write)]

      let of_void v = (of_void [@mode l v]) n v [@exclave_if_local l]]

      [%%template
      [@@@kind.default kp = tested_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] get (type a : kp) (t : a t @ l v) =
        (Ox_kernel.Addr.Ext.get [@mode v]) t [@exclave_if_local l]
      ;;]

      [%%template
      [@@@kind.default kp = tested_kinds]

      let[@inline] set (type a : kp mod external64) (t : a t @ local write) x =
        Ox_kernel.Addr.Ext.set t x
      ;;]

      module Imm = struct
        include Imm

        [%%template
        [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

        let of_void v = (of_void [@mode l v]) n v [@exclave_if_local l]]

        [%%template
        [@@@kind.default kp = tested_kinds]
        [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

        let[@inline] get (type a : kp) (t : a t @ l v) =
          (Ox_kernel.Addr.Ext.Imm.get [@mode v]) t [@exclave_if_local l]
        ;;]
      end
    end
  end

  module Alloc_ext = Alloc.Ext (Native)
  module _ = Test [@kind bits64] (Ptr.Ext) (Addr.Ext) (Slice.Ext) (Alloc_ext)

  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let%expect_test "of_ext" =
    let%with #(_, slice) = (Alloc_ext.with_bytes [@alloc a]) "\xDE\xAD" in
    let fst =
      (Slice.Ext.addr_at [@kind bits8] [@mode l]) slice #0L |> (Addr.of_ext [@mode l])
    in
    let snd =
      (Slice.Ext.addr_at [@kind bits8] [@mode l]) slice #1L |> (Addr.of_ext [@mode l])
    in
    print_s [%sexp [ (Addr.get fst : u8); (Addr.get snd : u8) ]];
    [%expect {| (222 173) |}];
    Addr.set fst (U8.of_int_exn 0xBE);
    Addr.set snd (U8.of_int_exn 0xEF);
    print_s [%sexp [ (Addr.get fst : u8); (Addr.get snd : u8) ]];
    [%expect {| (190 239) |}]
  ;;

  let%expect_test "modify of_ext" =
    let%with slice = (Alloc_ext.with_array [@alloc a]) [: 0; 0; 0 :] in
    let addr_at i =
      ((Slice.Ext.addr_at [@mode l]) slice i |> (Addr.of_ext [@mode l]))
      [@nontail] [@exclave_if_local l ~reasons:[ May_return_regional ]]
    in
    let fst = addr_at #0L in
    Addr.modify fst (-1);
    let snd = addr_at #1L in
    Addr.modify snd (-2);
    let trd = addr_at #2L in
    Addr.modify trd (-3);
    print_s [%sexp [ (Addr.get fst : int); (Addr.get snd : int); (Addr.get trd : int) ]];
    [%expect {| (-1 -2 -3) |}]
  ;;

  let%expect_test "to_ext is [Some] for ext bytes" =
    let%with #(_, slice) = (Alloc_ext.with_bytes [@alloc a]) "x" in
    let gen =
      (Slice.Ext.addr_at [@kind bits8] [@mode l]) slice #0L
      |> (Addr.of_ext [@mode l] [@alert "-offheap_generic"])
    in
    (match (Addr.to_ext [@mode l]) n gen with
     | T #(None, _) -> failwith "expected [Some _]"
     | T #(Some, ext) ->
       print_s [%sexp (U8.to_char ((Addr.Ext.get [@kind bits8] [@mode l]) ext) : char)];
       (Addr.Ext.set [@kind bits8]) ext (U8.of_char 'y'));
    [%expect {| x |}];
    print_s [%sexp (U8.to_char (Addr.get gen) : char)];
    [%expect {| y |}]
  ;;

  let%expect_test "to_ext is [None] for GC-managed array" =
    let%with slice = (Alloc.Val.with_array [@kind word] [@alloc a]) [: #1n :] in
    let gen = (Slice.addr_at [@kind word] [@mode l]) slice #0L in
    match (Addr.to_ext [@mode l]) n gen with
    | T #(None, _) -> ()
    | T #(Some, _) -> failwith "expected [None]"
  ;;

  let%expect_test "to_ext is [Some] for void addr" =
    (* References to [void]s do not point into the OCaml heap. *)
    match (Addr.to_ext [@mode l]) n ((Addr.of_void [@mode l]) #()) with
    | T #(None, _) -> failwith "expected [Some _]"
    | T #(Some, _) -> ()
  ;;]

  module%test Imm = struct
    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]
    [@@@mode v = (read_write, read, immutable)]

    let%expect_test "of_ext" =
      let%with slice =
        (Alloc_ext.Imm.with_array [@kind bits32] [@alloc a]) [: #15l; #16l :]
      in
      let fst =
        (Slice.Ext.Imm.addr_at [@kind bits32] [@mode l]) slice #0L
        |> (Addr.Imm.of_ext [@mode l])
      in
      let snd =
        (Slice.Ext.Imm.addr_at [@kind bits32] [@mode l]) slice #1L
        |> (Addr.Imm.of_ext [@mode l])
      in
      print_s [%sexp ((Addr.Imm.get [@mode v]) fst : i32)];
      [%expect {| 15 |}];
      print_s [%sexp ((Addr.Imm.get [@mode v]) snd : i32)];
      [%expect {| 16 |}]
    ;;

    let%expect_test "to_ext is [Some] for ext array" =
      let%with slice = (Alloc_ext.Imm.with_array [@kind word] [@alloc a]) [: #1n :] in
      let gen =
        (Slice.Ext.Imm.addr_at [@kind word] [@mode l v]) slice #0L
        |> (Addr.Imm.of_ext [@mode l v] [@alert "-offheap_generic"])
      in
      (match (Addr.Imm.to_ext [@mode l v]) n gen with
       | T #(None, _) -> failwith "expected [Some _]"
       | T #(Some, ext) ->
         print_s [%sexp ((Addr.Ext.Imm.get [@kind word] [@mode l v]) ext : isize)]);
      [%expect {| 1 |}]
    ;;

    let%expect_test "to_ext is [None] for GC-managed array" =
      let%with slice = (Alloc.Val.Imm.with_array [@kind word] [@alloc a]) [: #1n :] in
      let gen = (Slice.Imm.addr_at [@kind word] [@mode l v]) slice #0L in
      match (Addr.Imm.to_ext [@mode l v]) n gen with
      | T #(None, _) -> ()
      | T #(Some, _) -> failwith "expected [None]"
    ;;

    let%expect_test "to_ext is [Some] for void addr" =
      (* References to [void]s do not point into the OCaml heap. *)
      match (Addr.Imm.to_ext [@mode l v]) n ((Addr.Imm.of_void [@mode l v]) #()) with
      | T #(None, _) -> failwith "expected [Some _]"
      | T #(Some, _) -> ()
    ;;]
  end
end

[%%template
[@@@alloc a @ l = (heap_global, stack_local)]

let%expect_test "modify" =
  let addr = (Addr.of_ref [@mode l]) (ref "abcd") in
  print_s ([%sexp (addr : string addr)] [@alloc stack]);
  [%expect {| abcd |}];
  Addr.modify addr "efgh";
  print_s ([%sexp (addr : string addr)] [@alloc stack]);
  [%expect {| efgh |}]
;;

let%expect_test "modify (value_or_null mod external64)" =
  let%with slice = (Alloc.Val.with_array [@alloc a]) [: 'a'; 'b'; 'c'; 'd' :] in
  let addr = (Slice.addr_at [@mode l]) slice #3L in
  print_s ([%sexp (slice : char slice)] [@alloc stack]);
  [%expect {| (a b c d) |}];
  Addr.modify addr '#';
  print_s ([%sexp (slice : char slice)] [@alloc stack]);
  [%expect {| (a b c #) |}]
;;

let%expect_test "of_idx" =
  let arr : _ Alloc.pair# array =
    [| #{ fst = 'd'; snd = 'c' }; #{ fst = 'b'; snd = 'a' } |]
  in
  let addr =
    (Addr.of_idx [@mode l])
      arr
      (.idx_mut(Stdlib_stable.Idx_mut.unsafe_create_into_array 1).#snd)
  in
  print_s [%sexp (Addr.get addr : char)];
  [%expect {| a |}];
  Addr.set addr '`';
  print_s [%sexp (Addr.get addr : char)];
  [%expect {| ` |}];
  let pair : _ Alloc.mut_pair = { fst = 'b'; snd = 'a' } in
  let addr = (Addr.of_idx [@mode l]) pair (.snd) in
  print_s [%sexp (Addr.get addr : char)];
  [%expect {| a |}];
  Addr.set addr '`';
  print_s [%sexp (Addr.get addr : char)];
  [%expect {| ` |}]
;;

let%expect_test "of_idx_imm" =
  let pair : _ Alloc.pair = { fst = 'b'; snd = 'a' } in
  let addr = (Addr.of_idx_imm [@mode l]) pair (.snd) in
  print_s [%sexp ((Addr.get [@mode read]) addr : char)];
  [%expect {| a |}]
;;]

(* Unlike [modify], [swap_modify] does not accept [local] addrs, so these tests are not
   templated over allocators like the tests above. *)
let%expect_test "swap_modify" =
  let addr_a = Addr.of_ref (ref "abcd") in
  let addr_b = Addr.of_ref (ref "efgh") in
  print_s [%sexp [ (addr_a : string addr); (addr_b : string addr) ]];
  [%expect {| (abcd efgh) |}];
  (Addr.swap_modify [@kind value_or_null]) addr_a addr_b;
  print_s [%sexp [ (addr_a : string addr); (addr_b : string addr) ]];
  [%expect {| (efgh abcd) |}]
;;

module%test Imm = struct
  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]
  [@@@mode v = (read_write, read, write, immutable)]

  let%expect_test "of_idx" =
    let pair : (_ Alloc.pair# Alloc.pair[@kind value & value]) =
      { fst = #{ fst = 'd'; snd = 'c' }; snd = #{ fst = 'b'; snd = 'a' } }
    in
    let addr = (Addr.Imm.of_idx [@mode l v]) pair (.snd.#snd) in
    print_s [%sexp ((Addr.Imm.get [@mode v]) addr : char)];
    [%expect {| a |}];
    let pair : _ Alloc.pair = { fst = 'b'; snd = 'a' } in
    let addr = (Addr.Imm.of_idx [@mode l v]) pair (.snd) in
    print_s [%sexp ((Addr.Imm.get [@mode v]) addr : char)];
    [%expect {| a |}]
  ;;]
end]
