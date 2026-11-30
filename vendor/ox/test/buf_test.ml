open! Base
open! Ox
open Stdio

[%%template
[@@@kind_set.define tested = (bits64, bits32, bits16, bits8, float32, float64)]

let%expect_test "sanity check" =
  let open struct
    type h64 = I64.Hex_unsigned.t [@@deriving sexp_of]
    type h32 = I32.Hex_unsigned.t [@@deriving sexp_of]
  end in
  (* [buf] into a bigstring *)
  Buf.with_bigstring
    (Base_bigstring.of_string "\xFF\x01\x02\x03\x04\x05\x06\x07\x08")
    ~f:(fun buf ->
      (* common getters *)
      print_s [%sexp (Buf.length buf : i64)];
      [%expect {| 9 |}];
      print_s [%sexp (Mem.magic_get (Mem.add ((Buf.mem [@mode local]) buf) #1L) : h64)];
      [%expect {| 0x807060504030201 |}];
      print_s [%sexp (Buf.Checked.get_i64 buf #1L : h64)];
      [%expect {| 0x807060504030201 |}];
      print_s [%sexp (Buf.Checked.get_i32 buf #1L : h32)];
      [%expect {| 0x4030201 |}];
      print_s [%sexp (Buf.Checked.get_i16 buf #1L : i16)];
      [%expect {| 513 |}];
      print_s [%sexp (Buf.Checked.get_i8 buf #1L : i8)];
      [%expect {| 1 |}];
      (* copy to fresh string/bytes *)
      print_s [%sexp (Buf.to_string buf : string)];
      [%expect {| "\255\001\002\003\004\005\006\007\b" |}];
      print_s [%sexp (Buf.to_bytes buf : bytes)];
      [%expect {| "\255\001\002\003\004\005\006\007\b" |}];
      print_s ([%sexp ((Buf.to_string [@alloc stack]) buf : string)] [@alloc stack]);
      [%expect {| "\255\001\002\003\004\005\006\007\b" |}];
      print_s ([%sexp ((Buf.to_bytes [@alloc stack]) buf : bytes)] [@alloc stack]);
      [%expect {| "\255\001\002\003\004\005\006\007\b" |}]);
  (* [buf] into an [i64 array] *)
  let%with slice =
    (Alloc.Ext.with_array [@kind bits64])
      [: #0x2222222211111111L; #0x4444444433333333L; #0x6666666655555555L :]
  in
  let buf = (Buf.magic_of_slice [@kind bits64]) slice in
  print_s [%sexp (Buf.length buf : i64)];
  [%expect {| 24 |}];
  print_s
    [%sexp
      (#( Buf.Checked.get_i64 buf #0L
        , Buf.Checked.get_i64 buf #8L
        , Buf.Checked.get_i64 buf #16L )
       : #(h64 * h64 * h64))];
  [%expect {| (0x2222222211111111 0x4444444433333333 0x6666666655555555) |}];
  print_s
    [%sexp ((Buf.magic_to_slice [@kind bits32]) buf : (h32 Slice.Ext.t[@kind bits32]))];
  [%expect {| (0x11111111 0x22222222 0x33333333 0x44444444 0x55555555 0x66666666) |}];
  (* [buf] into an [i32 array] *)
  let%with slice =
    (Alloc.Ext.with_array [@kind bits32])
      [: #0x22222222l; #0x11111111l; #0x44444444l; #0x33333333l; #0x55555555l :]
  in
  let buf = (Buf.magic_of_slice [@kind bits32]) slice in
  print_s [%sexp (Buf.length buf : i64)];
  [%expect {| 20 |}];
  print_s
    [%sexp
      (#( Buf.Checked.get_i32 buf #0L
        , Buf.Checked.get_i32 buf #4L
        , Buf.Checked.get_i32 buf #8L
        , Buf.Checked.get_i32 buf #12L
        , Buf.Checked.get_i32 buf #16L )
       : #(h32 * h32 * h32 * h32 * h32))];
  [%expect {| (0x22222222 0x11111111 0x44444444 0x33333333 0x55555555) |}];
  Expect_test_helpers_base.require_does_raise (fun () ->
    ignore ((Buf.magic_to_slice [@kind bits64]) buf));
  [%expect
    {|
    (Invalid_argument
     "magic_to_slice: slice had length 20, but expected to be a multiple of 8")
    |}];
  print_s
    [%sexp
      ((Buf.magic_to_slice_trunc [@kind bits64]) buf : (h64 Slice.Ext.t[@kind bits64]))];
  [%expect {| (0x1111111122222222 0x3333333344444444) |}]
;;

module type Elt = sig
  type elt : k [@@kind k = tested]
end

module type [@mode v = (read, read_write)] Accessors = sig
  type t : any

  include Elt

  [@@@kind.default k = tested]

  val get : t @ local v -> i64 -> (elt[@kind k])
  val set : t @ local -> i64 -> (elt[@kind k]) -> unit
end

module Test
    (Boxing : sig
       include Elt

       [@@@kind.default k = tested]

       type v [@@deriving sexp_of]

       val quickcheck_generator_v : (v[@kind k]) Base_quickcheck.Generator.t
       val unbox_v : (v[@kind k]) -> (elt[@kind k])
       val equal_v : (elt[@kind k]) -> (elt[@kind k]) -> bool
     end)
    (Reference : sig
       type t [@@deriving sexp_of ~stackify]

       include sig
         [@@@alloc.default a @ l = (heap_global, stack_local)]

         val with_ : string -> (#(t * Buf.t) @ l -> 'b) @ local -> 'b
         val copy : t @ l -> t @ l
       end

       include
         (Accessors
         [@mode read_write]
         with type t := t
        [@with: type elt := (Boxing.elt[@kind k]) [@@kind k = tested]])

       val sub : t @ local -> pos:int -> len:int -> t
       val length : t @ local -> int
     end)
    (Buf_accessors : sig
       module Checked :
         (Accessors
         [@mode read]
         with type t := Buf.t
        [@with: type elt := (Boxing.elt[@kind k]) [@@kind k = tested]])

       module Unchecked :
         (Accessors
         [@mode read]
         with type t := Buf.t
        [@with: type elt := (Boxing.elt[@kind k]) [@@kind k = tested]])
     end) =
struct
  open Reference

  let does_raise (f : (unit -> unit) @ local) : bool =
    match f () with
    | () -> false
    | exception _ -> true
  ;;

  include struct
    [@@@kind.default k = tested]

    let[@mode read_write] test_set test_get t buf i v =
      (* Test unchecked set *)
      (Buf_accessors.Unchecked.set [@kind k]) buf i v;
      (Reference.set [@kind k]) t i v;
      (match test_get i with
       | `out_of_bounds -> assert false
       | `in_bounds ->
         let (`out_of_bounds | `in_bounds) = test_get I64.O.(i - #1L) in
         let (`out_of_bounds | `in_bounds) = test_get I64.O.(i + #1L) in
         ());
      (* Test checked set *)
      (Buf_accessors.Checked.set [@kind k]) buf i v;
      (Reference.set [@kind k]) t i v;
      match test_get i with
      | `out_of_bounds -> assert false
      | `in_bounds ->
        let (`out_of_bounds | `in_bounds) = test_get I64.O.(i - #1L) in
        let (`out_of_bounds | `in_bounds) = test_get I64.O.(i + #1L) in
        ()
    ;;

    let[@mode read] test_set _test_get _t _buf _i _v = ()
  end

  open Base_quickcheck

  [@@@alloc a @ l = (heap_global, stack_local)]
  [@@@mode v = (read_write, read)]

  let run_sub_advance_resize_tests () =
    let num_tested = ref 0 in
    let module Input = struct
      type t = original_contents:string * pos:int * len:int [@@deriving sexp_of]

      let quickcheck_shrinker = Shrinker.atomic

      let quickcheck_generator =
        let open Generator in
        let open Let_syntax in
        let%bind length = small_strictly_positive_int in
        let%bind original_contents = string_with_length ~length in
        let%bind pos = int_inclusive (-1) (length + 1) in
        let%bind len = int_inclusive (-1) (length + 1) in
        return (~original_contents, ~pos, ~len)
      ;;
    end
    in
    let compare_to_ref buf unchecked_buf t =
      let compare_res buf t =
        [%test_eq: int] (I64.to_int_exn (Buf.length buf)) (Reference.length t);
        for%loop i = #0L to I64.O.(Buf.length buf - #1L) do
          assert (
            (Boxing.equal_v [@kind bits8])
              ((Buf_accessors.Checked.get [@kind bits8]) buf i)
              ((Reference.get [@kind bits8]) t i))
        done
      in
      let buf_succeeds =
        try
          let _ : Buf.t = buf () in
          true
        with
        | _ -> false
      in
      let ref_succeeds =
        try
          let _ : t = t () in
          true
        with
        | _ -> false
      in
      [%test_eq: bool] buf_succeeds ref_succeeds;
      if buf_succeeds && ref_succeeds
      then (
        let t = t () in
        compare_res (buf ()) t;
        compare_res (unchecked_buf ()) t;
        ())
    in
    Test.run_exn (module Input) ~f:(fun (~original_contents, ~pos, ~len) ->
      let%with #(t, buf) = (with_ [@alloc a]) original_contents in
      let t = (copy [@alloc a]) t in
      Int.incr num_tested;
      let pos_i = I64.of_int pos in
      let len_i = I64.of_int len in
      compare_to_ref
        (fun () -> exclave_ (Buf.Checked.sub [@mode l v]) buf ~pos:pos_i ~len:len_i)
        (fun () -> exclave_ (Buf.Unchecked.sub [@mode l v]) buf ~pos:pos_i ~len:len_i)
        (fun () -> Reference.sub t ~pos ~len);
      compare_to_ref
        (fun () -> exclave_ (Buf.Checked.advance [@mode l v]) buf ~pos:pos_i)
        (fun () -> exclave_ (Buf.Unchecked.advance [@mode l v]) buf ~pos:pos_i)
        (fun () -> Reference.sub t ~pos ~len:(Reference.length t - pos));
      compare_to_ref
        (fun () -> exclave_ (Buf.Checked.resize [@mode l v]) buf ~len:len_i)
        (fun () -> exclave_ (Buf.Unchecked.resize [@mode l v]) buf ~len:len_i)
        (fun () -> Reference.sub t ~pos:0 ~len);
      ());
    !num_tested
  ;;

  let%expect_test "run tests of [sub] [advance] [resize]" =
    Stdlib.print_int (run_sub_advance_resize_tests ());
    [%expect {| 10000 |}]
  ;;

  [@@@kind k = tested]

  let run_get_set_tests () =
    let num_tested = ref 0 in
    let module Input = struct
      type t = original_contents:string * i:int * v:(Boxing.v[@kind k])
      [@@deriving sexp_of]

      let quickcheck_shrinker = Shrinker.atomic

      let quickcheck_generator =
        let open Generator in
        let open Let_syntax in
        let size =
          (Ptr.array_element_size_in_bytes [@kind k]) (Ptr.null ()) |> I64.to_int_exn
        in
        let%bind length = small_positive_or_zero_int |> filter ~f:[%eta _ >= size] in
        let%bind original_contents = string_with_length ~length
        and i = int_inclusive 0 (length - size)
        and v = [%generator: (Boxing.v[@kind k])] in
        return (~original_contents, ~i, ~v)
      ;;
    end
    in
    Test.run_exn (module Input) ~f:(fun (~original_contents, ~i, ~v) ->
      let i = I64.of_int i in
      let v = (Boxing.unbox_v [@kind k]) v in
      let%with #(t, buf) = (with_ [@alloc a]) original_contents in
      let t = (copy [@alloc a]) t in
      let test_get i =
        match[@exclave_if_local l ~reasons:[ May_return_regional; Will_return_unboxed ]]
          (Reference.get [@kind k]) t i
        with
        | exception _ ->
          assert (
            does_raise (fun () ->
              let _result = (Buf_accessors.Checked.get [@kind k]) buf i in
              ()));
          `out_of_bounds
        | reference_result ->
          let unchecked_result = (Buf_accessors.Unchecked.get [@kind k]) buf i in
          let checked_result = (Buf_accessors.Checked.get [@kind k]) buf i in
          assert ((Boxing.equal_v [@kind k]) reference_result unchecked_result);
          assert ((Boxing.equal_v [@kind k]) reference_result checked_result);
          `in_bounds
      in
      match test_get i with
      | `out_of_bounds -> assert false
      | `in_bounds ->
        Int.incr num_tested;
        (test_set [@kind k] [@mode v]) test_get t buf i v;
        let len = Buf.length buf in
        let size = (Ptr.array_element_size_in_bytes [@kind k]) (Ptr.null ()) in
        let oob_pos =
          I64.O.
            [| I64.min_value
             ; I64.min_value + #1L
             ; -#1L
             ; len - size + #1L
             ; len
             ; I64.max_value - #1L
             ; I64.max_value
            |]
        in
        (Array.iter [@kind bits64]) oob_pos ~f:(fun oob_pos ->
          assert (
            does_raise (fun () ->
              let _result = (Buf_accessors.Checked.get [@kind k]) buf oob_pos in
              ()));
          assert (
            does_raise (fun () -> (Buf_accessors.Checked.set [@kind k]) buf oob_pos v)))
        [@nontail]);
    !num_tested
  ;;

  let%expect_test "run tests of [get] [set]" =
    Stdlib.print_int (run_get_set_tests ());
    [%expect {| 10000 |}]
  ;;
end

module Buf_checked_common = struct
  module Buf = Buf.Checked

  let[@kind bits64] get buf i = Buf.get_i64 buf i
  let[@kind bits32] get buf i = Buf.get_i32 buf i
  let[@kind bits16] get buf i = Buf.get_i16 buf i
  let[@kind float32] get buf i = Buf.get_f32 buf i
  let[@kind float64] get buf i = Buf.get_f64 buf i
  let[@kind bits64] set buf i v = Buf.set_i64 buf i v
  let[@kind bits32] set buf i v = Buf.set_i32 buf i v
  let[@kind bits16] set buf i v = Buf.set_i16 buf i v
  let[@kind float32] set buf i v = Buf.set_f32 buf i v
  let[@kind float64] set buf i v = Buf.set_f64 buf i v
end

module Buf_unchecked_common = struct
  module Buf = Buf.Unchecked

  let[@kind bits64] get buf i = Buf.get_i64 buf i
  let[@kind bits32] get buf i = Buf.get_i32 buf i
  let[@kind bits16] get buf i = Buf.get_i16 buf i
  let[@kind float32] get buf i = Buf.get_f32 buf i
  let[@kind float64] get buf i = Buf.get_f64 buf i
  let[@kind bits64] set buf i v = Buf.set_i64 buf i v
  let[@kind bits32] set buf i v = Buf.set_i32 buf i v
  let[@kind bits16] set buf i v = Buf.set_i16 buf i v
  let[@kind float32] set buf i v = Buf.set_f32 buf i v
  let[@kind float64] set buf i v = Buf.set_f64 buf i v
end

module Buf_signed = struct
  module Checked = struct
    include Buf_checked_common

    let[@kind bits8] get = Buf.get_i8
    let[@kind bits8] set = Buf.set_i8
  end

  module Unchecked = struct
    include Buf_unchecked_common

    let[@kind bits8] get = Buf.get_i8
    let[@kind bits8] set = Buf.set_i8
  end
end

module Buf_unsigned = struct
  module Checked = struct
    include Buf_checked_common

    let[@kind bits8] get = Buf.get_u8
    let[@kind bits8] set = Buf.set_u8
  end

  module Unchecked = struct
    include Buf_unchecked_common

    let[@kind bits8] get = Buf.get_u8
    let[@kind bits8] set = Buf.set_u8
  end
end

module Elt_common = struct
  type elt = i64 [@@kind bits64]
  type elt = i32 [@@kind bits32]
  type elt = i16 [@@kind bits16]
  type elt = f32 [@@kind float32]
  type elt = f64 [@@kind float64]
end

module Elt_signed = struct
  include Elt_common

  type elt = i8 [@@kind bits8]
end

module Elt_unsigned = struct
  include Elt_common

  type elt = u8 [@@kind bits8]
end

module Boxing_common = struct
  include Elt_common

  type v = Int64.t [@@kind bits64] [@@deriving sexp_of]
  type v = Int32.t [@@kind bits32] [@@deriving sexp_of]
  type v = Int.t [@@kind bits16] [@@deriving sexp_of]
  type v = Float32.t [@@kind float32] [@@deriving sexp_of]
  type v = Float.t [@@kind float64] [@@deriving sexp_of]

  let[@kind bits64] quickcheck_generator_v = Base_quickcheck.Generator.int64
  let[@kind bits32] quickcheck_generator_v = Base_quickcheck.Generator.int32
  let[@kind bits16] quickcheck_generator_v = Base_quickcheck.Generator.int
  let[@kind float32] quickcheck_generator_v = Float32.quickcheck_generator
  let[@kind float64] quickcheck_generator_v = Base_quickcheck.Generator.float
  let[@kind bits64] unbox_v = I64.unbox
  let[@kind bits32] unbox_v = I32.unbox
  let[@kind bits16] unbox_v = I16.of_int_trunc
  let[@kind float32] unbox_v = F32.unbox
  let[@kind float64] unbox_v = F64.unbox
  let[@kind bits64] equal_v = I64.equal
  let[@kind bits32] equal_v = I32.equal
  let[@kind bits16] equal_v = I16.equal
  let[@kind float32] equal_v x y = [%compare.equal: F32.t] x y
  let[@kind float64] equal_v x y = [%compare.equal: F64.t] x y
end

module Boxing_signed = struct
  include Boxing_common
  include Elt_signed

  type v = Int.t [@@kind bits8] [@@deriving sexp_of]

  let[@kind bits8] quickcheck_generator_v = Base_quickcheck.Generator.int
  let[@kind bits8] unbox_v v : i8 = I8.of_int_trunc v
  let[@kind bits8] equal_v = I8.equal
end

module Boxing_unsigned = struct
  include Boxing_common
  include Elt_unsigned

  type v = Int.t [@@kind bits8] [@@deriving sexp_of]

  let[@kind bits8] quickcheck_generator_v = Base_quickcheck.Generator.int
  let[@kind bits8] unbox_v v : u8 = U8.of_int_trunc v
  let[@kind bits8] equal_v = U8.equal
end

module Bytes_int8 = struct
  external bytes_get : (bytes[@local_opt]) -> int -> char = "%bytes_safe_get"
  external bytes_set : (bytes[@local_opt]) -> int -> char -> unit = "%bytes_safe_set"

  let get_int8 t i =
    let v = Char.to_int (bytes_get t (I64.to_int_exn i)) in
    if v >= 128 then v - 256 else v
  ;;

  let get_uint8 t i = Char.to_int (bytes_get t (I64.to_int_exn i))

  (* setting is the same *)
  let set_int8 t i v = bytes_set t (I64.to_int_exn i) (Char.of_int_exn (v land 0xFF))
end

module Bytes_ref_common = struct
  include Bytes
  include Unboxed_indexing.Bytes.Indexed_by_int64
  include Bytes_int8

  let[@kind bits64] get = get_int64
  let[@kind bits32] get = get_int32
  let[@kind bits16] get t i = get_int16 t i
  let[@kind float32] get = get_float32
  let[@kind float64] get t i = F64.of_bits (get_int64 t i)
  let[@kind bits64] set = set_int64
  let[@kind bits32] set = set_int32
  let[@kind bits16] set t i v = set_int16 t i v
  let[@kind float32] set = set_float32
  let[@kind float64] set t i v = set_int64 t i (F64.to_bits v)

  let with_ string (f @ local) =
    (Alloc.Ext.with_bytes [@alloc a]) string (fun #(t, slice) ->
      f #(t, (Buf.of_slice [@mode l]) slice) [@nontail])
    [@nontail]
  [@@alloc a @ l = (heap_global, stack_local)]
  ;;
end

module Bytes_ref_signed = struct
  include Bytes_ref_common

  let[@kind bits8] get t i = I8.of_int_trunc (get_int8 t i)
  let[@kind bits8] set t i v = set_int8 t i (I8.to_int v)
end

module Bytes_ref_unsigned = struct
  include Bytes_ref_common

  let[@kind bits8] get t i = U8.of_int_trunc (get_uint8 t i)
  let[@kind bits8] set t i v = set_int8 t i (U8.to_int v)
end

module Bigstring_ref_common = struct
  include Base_bigstring
  include Unboxed_indexing.Bigstring.Indexed_by_int64

  (* [Bigstring]s don't have a [copy [@alloc stack]] *)
  let%template copy = copy [@@alloc stack]
  let[@kind bits64] get = get_int64
  let[@kind bits32] get = get_int32
  let[@kind bits16] get t i = get_int16 t i
  let[@kind float32] get = get_float32
  let[@kind float64] get t i = F64.of_bits (get_int64 t i)
  let[@kind bits64] set = set_int64
  let[@kind bits32] set = set_int32
  let[@kind bits16] set t i v = set_int16 t i v
  let[@kind float32] set = set_float32
  let[@kind float64] set t i v = set_int64 t i (F64.to_bits v)

  let with_ string f =
    let bs = Base_bigstring.of_string string in
    Buf.with_bigstring bs ~f:(fun buf ->
      let buf = Buf.unsafe_globalize buf in
      f #(bs, buf) [@nontail])
    [@nontail]
  [@@alloc a = (stack, heap)]
  ;;
end

module Bigstring_ref_signed = struct
  include Bigstring_ref_common

  let[@kind bits8] get t i = Unboxed_indexing.Bigstring.Indexed_by_int64.get_int8 t i
  let[@kind bits8] set t i v = Unboxed_indexing.Bigstring.Indexed_by_int64.set_int8 t i v
end

module Bigstring_ref_unsigned = struct
  include Bigstring_ref_common

  let[@kind bits8] get t i =
    Unboxed_indexing.Bigstring.Indexed_by_int64.get_int8 t i |> U8.of_i8_wrapping
  ;;

  let[@kind bits8] set t i v =
    Unboxed_indexing.Bigstring.Indexed_by_int64.set_int8 t i (U8.to_i8_wrapping v)
  ;;
end

module _ = Test (Boxing_signed) (Bytes_ref_signed) (Buf_signed)
module _ = Test (Boxing_unsigned) (Bytes_ref_unsigned) (Buf_unsigned)
module _ = Test (Boxing_signed) (Bigstring_ref_signed) (Buf_signed)
module _ = Test (Boxing_unsigned) (Bigstring_ref_unsigned) (Buf_unsigned)]
