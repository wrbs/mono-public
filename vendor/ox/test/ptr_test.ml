open! Base
open! Ox
open Stdio

[%%template
[@@@kind_set.define tested_kinds = (base_or_null, bits8, bits16, void, bits64 & bits64)]

let%expect_test "external pointer raw addresses" =
  let address = #0x1234L in
  let ptr : int Ptr.Ext.t = Ptr.Ext.create address in
  let imm_ptr : int Ptr.Ext.Imm.t = Ptr.Ext.Imm.create address in
  Expect_test_helpers_base.require (I64.equal (Ptr.Ext.to_raw_address ptr) address);
  Expect_test_helpers_base.require
    (I64.equal (Ptr.Ext.Imm.to_raw_address imm_ptr) address);
  let address = #0x1234n in
  let ptr : int Ptr.Isize.Ext.t = Ptr.Isize.Ext.create address in
  let imm_ptr : int Ptr.Isize.Ext.Imm.t = Ptr.Isize.Ext.Imm.create address in
  Expect_test_helpers_base.require
    (Isize.equal (Ptr.Isize.Ext.to_raw_address ptr) address);
  Expect_test_helpers_base.require
    (Isize.equal (Ptr.Isize.Ext.Imm.to_raw_address imm_ptr) address)
;;

let%expect_test "external pointer and address identity" =
  let int_ptr : int Ptr.Ext.t = Ptr.Ext.create #0x1234L in
  let char_ptr : char Ptr.Ext.t = Ptr.Ext.create #0x1234L in
  let other_ptr : int Ptr.Ext.t = Ptr.Ext.create #0x5678L in
  Expect_test_helpers_base.require (Ptr.Ext.equal_address int_ptr char_ptr);
  Expect_test_helpers_base.require (not (Ptr.Ext.equal_address int_ptr other_ptr));
  let int_addr = Addr.Ext.unsafe_of_ptr int_ptr in
  let char_addr = Addr.Ext.unsafe_of_ptr char_ptr in
  let other_addr = Addr.Ext.unsafe_of_ptr other_ptr in
  Expect_test_helpers_base.require (Addr.Ext.equal_address int_addr char_addr);
  Expect_test_helpers_base.require (not (Addr.Ext.equal_address int_addr other_addr))
;;

module Noncrossing8 : sig
  type t : bits8 [@@deriving sexp ~stackify]
end = struct
  type t = u8 [@@deriving sexp ~stackify]
end

module Noncrossing16 : sig
  type t : bits16 [@@deriving sexp ~stackify]

  val of_i16 : i16 -> t
end = struct
  type t = i16 [@@deriving sexp ~stackify]

  let of_i16 i16 = i16
end

module Noncrossing32 : sig
  type t : bits32 [@@deriving sexp ~stackify]
end = struct
  type t = I32.Hex_unsigned.t [@@deriving sexp ~stackify]
end

module%template
  [@kind k = (value_or_null & bits64, bits64)]
  Test
    (Ptr : sig
       include
         Ptr.S
         [@kind k] [@mode read_write]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t

       module Imm : sig
         include
           Ptr.S
           [@kind k] [@mode immutable]
           with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t

         (* External and generic pointers expose that they use different [[@@layout_poly]]
            [get]/[set] primitives, so to abstract over the two we accept kind-templated
            bindings instead. *)
         [%%template:
         [@@@kind.default kp = tested_kinds]
         [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

         val unsafe_get : ('a : kp). 'a t @ l v -> 'a @ l v [@@zero_alloc]]
       end

       include Ptr.Mut with type ('a : any) t := 'a t and type ('a : any) imm := 'a Imm.t

       [%%template:
       [@@@kind.default kp = tested_kinds]

       val unsafe_set : ('a : kp mod external64). 'a t @ local write -> 'a -> unit
       [@@zero_alloc]

       [@@@mode.default l = (global, local), v = (read_write, read)]

       val unsafe_get : ('a : kp). 'a t @ l v -> 'a @ l v [@@zero_alloc]]
     end)
    (Slice : sig
       include Slice.S [@kind k] [@mode read_write] with type ('a : any) ptr := 'a Ptr.t

       module Imm :
         Slice.S [@kind k] [@mode immutable] with type ('a : any) ptr := 'a Ptr.Imm.t
     end)
    (Alloc : Ox_kernel_test.Alloc.S_with_imm
             with type ('a : any) t := 'a Slice.t
              and type ('a : any) Imm.t := 'a Slice.Imm.t) =
struct
  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let%expect_test "reinterpret_kind is local_opt" =
    let%with #(_, slice) = (Alloc.with_bytes [@alloc a]) "\xEF\xBE\xAD\xDE" in
    let ptr8 : Noncrossing8.t Ptr.t @ l =
      slice |> (Slice.ptr [@mode l]) |> (Ptr.reinterpret_type [@kind bits8])
    in
    let ptr32 : Noncrossing32.t Ptr.t @ l = Ptr.reinterpret_kind ptr8 in
    print_s
      ([%sexp ((Ptr.unsafe_get [@kind bits32] [@mode l]) ptr32 : Noncrossing32.t)]
      [@alloc a]);
    [%expect {| 0xdeadbeef |}];
    let ptr16 : Noncrossing16.t Ptr.t = Ptr.reinterpret_kind ptr32 in
    (Ptr.unsafe_set [@kind bits16]) ptr16 (Noncrossing16.of_i16 #0xDEADS);
    (Ptr.unsafe_set [@kind bits16])
      ((Ptr.advance [@kind bits16] [@mode l]) ptr16 ~by:#1L)
      (Noncrossing16.of_i16 #0xBEEFS);
    print_s
      ([%sexp ((Ptr.unsafe_get [@kind bits32] [@mode l]) ptr32 : Noncrossing32.t)]
      [@alloc a]);
    [%expect {| 0xbeefdead |}]
  ;;]

  module%test Imm = struct
    [%%template
    [@@@alloc a @ l = (heap_global, stack_local)]

    let%expect_test "reinterpret_kind is local_opt" =
      let%with #(_, slice) = (Alloc.Imm.with_bytes [@alloc a]) "\xEF\xBE\xAD\xDE" in
      let ptr8 : Noncrossing8.t Ptr.Imm.t @ l =
        slice |> (Slice.Imm.ptr [@mode l]) |> (Ptr.Imm.reinterpret_type [@kind bits8])
      in
      let ptr32 : Noncrossing32.t Ptr.Imm.t @ l = Ptr.Imm.reinterpret_kind ptr8 in
      print_s
        ([%sexp ((Ptr.Imm.unsafe_get [@kind bits32] [@mode l]) ptr32 : Noncrossing32.t)]
        [@alloc a]);
      [%expect {| 0xdeadbeef |}]
    ;;]
  end
end

module _ =
  Test [@kind bits64]
    (struct
      include Ptr.Ext

      [%%template
      [@@@kind.default kp = tested_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
        (Ox.Ptr.Ext.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]

      [%%template
      [@@@kind.default kp = tested_kinds]

      let[@inline] unsafe_set (type a : kp mod external64) (t : a t @ local write) x =
        Ox.Ptr.Ext.unsafe_set t x
      ;;]

      module Imm = struct
        include Ptr.Ext.Imm

        [%%template
        [@@@kind.default kp = tested_kinds]
        [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

        let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
          (Ox.Ptr.Ext.Imm.unsafe_get [@mode v]) t [@exclave_if_local l]
        ;;]
      end
    end)
    (struct
      include Slice.Ext

      type ('a : any) addr = 'a Addr.Ext.t

      module Imm = struct
        include Imm

        type ('a : any) addr = 'a Addr.Ext.Imm.t
      end
    end)
    (Ox_kernel_test.Alloc.Ext (struct
         let n = Native_witness.t
       end))

module _ =
  Test [@kind value_or_null & bits64]
    (struct
      include Ptr

      [%%template
      [@@@kind.default kp = tested_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
        (Ox.Ptr.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]

      [%%template
      [@@@kind.default kp = tested_kinds]

      let[@inline] unsafe_set (type a : kp mod external64) (t : a t @ local write) x =
        Ox.Ptr.unsafe_set t x
      ;;]

      module Imm = struct
        include Ptr.Imm

        [%%template
        [@@@kind.default kp = tested_kinds]
        [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

        let[@inline] unsafe_get (type a : kp) (t : a t @ l v) =
          (Ox.Ptr.Imm.unsafe_get [@mode v]) t [@exclave_if_local l]
        ;;]
      end
    end)
    (struct
      include Slice

      type ('a : any) addr = 'a Addr.t

      module Imm = struct
        include Imm

        type ('a : any) addr = 'a Addr.Imm.t
      end
    end)
    (Ox_kernel_test.Alloc.Val)]
