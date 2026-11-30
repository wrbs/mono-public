open! Base
open! Ox
open Stdio

(* 1. A SIMPLE SANITY CHECK *)

[%%template
[@@@alloc a @ l = (heap_global, stack_local)]
[@@@mode v = (read_write, read)]

let%expect_test "sanity check" =
  let%with #(_, slice) =
    (* IMPORTANT: Bottom bit must be 1 for the [value] sanity check to be safe. *)
    (Alloc.Ext.with_bytes [@alloc a]) "\x01\x02\x03\x04\x05\x06\x07\x08"
  in
  let mem = slice |> (Slice.Ext.ptr [@mode l]) |> Mem.of_ptr in
  print_s [%sexp ((Mem.magic_get [@mode v]) mem : I64.Hex_unsigned.t)];
  [%expect {| 0x807060504030201 |}];
  print_s [%sexp ((Mem.magic_get [@mode v]) mem : Int.Hex.t)];
  [%expect {| 0x403830282018100 |}];
  print_s [%sexp ((Mem.magic_get [@mode v]) mem : I32.Hex_unsigned.t)];
  [%expect {| 0x4030201 |}];
  print_s [%sexp ((Mem.magic_get [@mode v]) mem : I16.t)];
  [%expect {| 513 |}];
  print_s [%sexp ((Mem.magic_get [@mode v]) mem : I8.t)];
  [%expect {| 1 |}]
;;]

(* 2. QUICKCHECK TESTS AGAINST [BIGSTRING] AND [BYTES] *)

[%%template
[@@@kind_set.define tested = (bits64, bits32, bits16, bits8, float32)]

type elt = i64 [@@kind bits64]
type elt = i32 [@@kind bits32]
type elt = i16 [@@kind bits16]
type elt = u8 [@@kind bits8]
type elt = f32 [@@kind float32]

module%template Test
    (Reference : sig
       type t [@@deriving sexp_of ~stackify]

       include sig
         [@@@alloc.default a @ l = (heap_global, stack_local)]

         val with_ : string -> (#(t * Mem.t) @ l -> 'b) @ local -> 'b
         val copy : t @ l -> t @ l
       end

       val get_int64 : t @ local -> i64 -> i64
       val get_int32 : t @ local -> i64 -> i32
       val set_int64 : t @ local -> i64 -> i64 -> unit
       val set_int32 : t @ local -> i64 -> i32 -> unit
       val get_float32 : t @ local -> i64 -> f32
       val set_float32 : t @ local -> i64 -> f32 -> unit

       (* These are implemented by returning into an [i64]; we'll convert to an [i16] and
          [u8] in the functor *)

       val get_int16 : t @ local -> i64 -> i16
       val set_int16 : t @ local -> i64 -> i16 -> unit
       val get_int8 : t @ local -> i64 -> i8
       val set_int8 : t @ local -> i64 -> i8 -> unit
     end)
    (Mem_getters : sig
       [%%template:
       [@@@kind.default k = tested]

       val get : Mem.t @ l v -> (elt[@kind k]) @ l
       [@@mode l = (global, local), v = (read_write, read)]

       val set : Mem.t @ local write -> (elt[@kind k]) -> unit]
     end) =
struct
  open Reference

  (* Abuse ppx_template to simplify testing [magic_get] and [magic_set] against the
     old-fashioned [Unboxed_indexing] library *)
  let[@kind bits64] get = get_int64
  let[@kind bits32] get = get_int32
  let[@kind bits16] get t i = get_int16 t i
  let[@kind bits8] get t i = get_int8 t i |> U8.of_i8_wrapping
  let[@kind bits64] set = set_int64
  let[@kind bits32] set = set_int32
  let[@kind bits16] set t i v = set_int16 t i v
  let[@kind bits8] set t i v = set_int8 t i (U8.to_i8_wrapping v)
  let[@kind float32] get = get_float32
  let[@kind float32] set = set_float32

  (* Also abuse ppx_template to get quickcheck generators and equality functions for value
     types *)
  type v = Int64.t [@@kind bits64] [@@deriving equal, sexp_of]
  type v = Int32.t [@@kind bits32] [@@deriving equal, sexp_of]
  type v = Int.t [@@kind bits16, bits8] [@@deriving equal, sexp_of]
  type v = Float32.t [@@kind float32] [@@deriving compare, sexp_of]

  let%template[@kind k = float32] equal_v = [%compare.equal: (v[@kind float32])]

  include struct
    let[@kind bits64] quickcheck_generator_v = Base_quickcheck.Generator.int64
    let[@kind bits32] quickcheck_generator_v = Base_quickcheck.Generator.int32
    let[@kind bits16] quickcheck_generator_v = Base_quickcheck.Generator.int
    let[@kind bits8] quickcheck_generator_v = Base_quickcheck.Generator.int
    let[@kind float32] quickcheck_generator_v = Float32.quickcheck_generator
    let[@kind bits64] unbox_v = I64.unbox
    let[@kind bits32] unbox_v = I32.unbox
    let[@kind bits16] unbox_v = I16.of_int_trunc
    let[@kind bits8] unbox_v = U8.of_int_trunc
    let[@kind float32] unbox_v = F32.unbox
    let[@kind bits64] box_v = I64.box
    let[@kind bits32] box_v = I32.box
    let[@kind bits16] box_v = I16.to_int
    let[@kind bits8] box_v = U8.to_int
    let[@kind float32] box_v = F32.box

    [@@@kind.default k = tested]

    let equal_v x y = (equal_v [@kind k]) ((box_v [@kind k]) x) ((box_v [@kind k]) y)

    let[@mode read_write] test_set test_get t mem i v =
      (set [@kind k]) t i v;
      (Mem_getters.set [@kind k]) mem v;
      match (test_get i : (_ Option.t[@kind bits64])) with
      | None -> assert false
      | Some _ ->
        (* Test that neighboring memory uncorrupted, if possible *)
        let (None | Some _) = test_get I64.O.(i - #1L) in
        let (None | Some _) = test_get I64.O.(i + #1L) in
        ()
    ;;

    (* We don't test writing on the [read] mode *)

    let[@mode read] test_set _test_get _t _mem _i _v = ()
  end

  [@@@alloc a @ l = (heap_global, stack_local)]
  [@@@mode v = (read_write, read)]
  [@@@kind k = tested]

  let run_tests () =
    (* This test stresses:
       - [add] (to advance the [mem] to the tested position)
       - [to_ptr] (to create a [ptr] from the advanced [mem])
       - [magic_get]
       - [magic_set]
    *)
    let num_tested = ref 0 in
    let open Base_quickcheck in
    let module Input = struct
      type t = original_contents:string * i:int * v:(v[@kind k]) [@@deriving sexp_of]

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
        and v = [%generator: (v[@kind k])] in
        return (~original_contents, ~i, ~v)
      ;;
    end
    in
    Test.run_exn
      ~f:(fun (~original_contents, ~i, ~v) ->
        let i = I64.of_int i in
        let v = (unbox_v [@kind k]) v in
        let%with #(t, mem) = with_ original_contents in
        let t = (copy [@alloc a]) t in
        let test_get i : (_ Option.t[@kind bits64]) @ l =
          match[@exclave_if_local l ~reasons:[ May_return_regional; Will_return_unboxed ]]
            (get [@kind k]) t i
          with
          | exception _ -> None
          | reference_result ->
            let advanced = Mem.add mem i in
            let ptr = (Mem.to_ptr [@mode v]) advanced in
            let mem_result = (Mem_getters.get [@kind k] [@mode l v]) advanced in
            let ptr_result = (Ptr.Ext.unsafe_get [@mode v]) ptr in
            assert ((equal_v [@kind k]) reference_result mem_result);
            assert ((equal_v [@kind k]) reference_result ptr_result);
            Some advanced
        in
        match test_get i with
        | None -> assert false
        | Some mem ->
          Int.incr num_tested;
          (test_set [@kind k] [@mode v]) test_get t mem i v;
          ())
      (module Input);
    !num_tested
  ;;

  let%expect_test "run tests" =
    Stdlib.print_int (run_tests ());
    [%expect {| 10000 |}]
  ;;
end

module Bytes_for_testing = struct
  include Bytes
  include Unboxed_indexing.Bytes.Indexed_by_int64

  (* This branch of tests stresses [of_ptr] by using [Alloc.Ext] to source [ptr]s and
     converting them to [mem]s *)

  let%template with_ string (f @ local) =
    (Alloc.Ext.with_bytes [@alloc a]) string (fun #(t, slice) ->
      f #(t, slice |> (Slice.Ext.ptr [@mode l]) |> Mem.of_ptr) [@nontail])
    [@nontail]
  [@@alloc a @ l = (heap_global, stack_local)]
  ;;
end

module Mem_magic = struct
  [%%template
  [@@@kind.default k = tested]
  [@@@mode.default l = (global, local), v = (read_write, read)]

  let get (type a : k) (t @ l v) : a @ l =
    (Mem.magic_get [@mode v]) t [@exclave_if_local l]
  ;;]

  [%%template
  [@@@kind.default k = tested]

  let set (type a : k mod external64) t (x : a) = Mem.magic_set t x]
end]

module Bigstring_for_testing = struct
  include Base_bigstring
  include Unboxed_indexing.Bigstring.Indexed_by_int64

  (* [Bigstring]s don't have a [copy [@alloc stack]] *)
  let%template copy = copy [@@alloc stack]

  (* This branch of tests stresses [with_bigstring] *)

  let%template with_ string f =
    let bs = Base_bigstring.of_string string in
    Mem.with_bigstring bs ~f:(fun mem ->
      (* This is "safe" because the test functor actually does not let the pointer escape,
         even when passing it to functions that are [@ global] for mode-polymorphism
         purposes *)
      let mem = Mem.unsafe_globalize mem in
      f #(bs, mem) [@nontail])
    [@nontail]
  [@@alloc a = (stack, heap)]
  ;;
end

(* We test a selection of the specialized [get] and [set] functions rigorously. Corner
   cases for all such functions are tested in step 3 later. *)
module Mem_specialized = struct
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read)]

  let[@kind bits64] get = Mem.get_i64
  let[@kind bits32] get = Mem.get_i32
  let[@kind bits16] get = Mem.get_i16
  let[@kind bits8] get = Mem.get_u8
  let[@kind float32] get (t @ l v) : f32 = (Mem.magic_get [@mode v]) t [@nontail]]

  [%%template
  let[@kind bits64] set = Mem.set_i64
  let[@kind bits32] set = Mem.set_i32
  let[@kind bits16] set = Mem.set_i16
  let[@kind bits8] set = Mem.set_u8
  let[@kind float32] set t (x : f32) = Mem.magic_set t x]
end

module _ = Test (Bytes_for_testing) (Mem_magic)
module _ = Test (Bytes_for_testing) (Mem_specialized)
module _ = Test (Bigstring_for_testing) (Mem_magic)
module _ = Test (Bigstring_for_testing) (Mem_specialized)

(* 3. SANITY CHECK COMPARE & DIFF *)

let%expect_test "test [Compare_address] against [compare_address]" =
  let module Int64 = struct
    include Int64

    let quickcheck_generator = Base_quickcheck.quickcheck_generator_int64
    let quickcheck_shrinker = Base_quickcheck.quickcheck_shrinker_int64
  end
  in
  let test infix lift =
    Expect_test_helpers_base.quickcheck_m
      (module struct
        type t = Int64.t * Int64.t [@@deriving quickcheck ~generator ~shrinker, sexp]
      end)
      ~f:(fun (m1, m2) ->
        let m1 = m1 |> I64.unbox |> Mem.create in
        let m2 = m2 |> I64.unbox |> Mem.create in
        Expect_test_helpers_base.require_equal
          (module Bool)
          (infix m1 m2)
          (lift (Mem.compare_address m1 m2) #0L))
  in
  let open Mem.Compare_address in
  test ( = ) I64.( = );
  test ( <> ) I64.( <> );
  test ( < ) I64.( < );
  test ( > ) I64.( > );
  test ( <= ) I64.( <= );
  test ( >= ) I64.( >= )
;;

let%expect_test "test [sub] against [add]" =
  let module Int64 = struct
    include Int64

    let quickcheck_generator = Base_quickcheck.quickcheck_generator_int64
    let quickcheck_shrinker = Base_quickcheck.quickcheck_shrinker_int64
  end
  in
  Expect_test_helpers_base.quickcheck_m
    (module struct
      type t = Int64.t * Int64.t [@@deriving quickcheck ~generator ~shrinker, sexp]
    end)
    ~f:(fun (m, d) ->
      let m = m |> I64.unbox |> Mem.create in
      let du = d |> I64.unbox in
      Expect_test_helpers_base.require_equal
        (module Int64)
        d
        (I64.box (Mem.sub (Mem.add m du) m)))
;;

(* 4. SANITY CHECK [AS_BIGSTRING] *)

[%%template
[@@@alloc.default a @ l = heap_global]

let as_bigstring_create mem ~len = (Mem.As_bigstring.create [@inlined]) mem ~len]

[%%template
[@@@alloc.default a @ l = stack_local]

let as_bigstring_create mem ~len =
  (Mem.As_bigstring.create_local [@inlined]) mem ~len [@exclave_if_stack a]
;;]

[%%template
[@@@alloc.default a @ l = (heap_global, stack_local)]

let%expect_test "As_bigstring.create null" =
  let buf = (as_bigstring_create [@alloc a]) Mem.null ~len:#0L in
  (* poly operations work *)
  Expect_test_helpers_base.require
    (Stdlib.( = ) (buf :> Base_bigstring.t) Base_bigstring.empty);
  [%expect {| |}];
  (* we can safely manipulate this bigstring *)
  print_s ([%sexp ((buf :> Base_bigstring.t) : Base_bigstring.t)] [@alloc a]);
  [%expect {| "" |}];
  ((* we can also safely point it somewhere defined and up the size *)
   let%with #(_, #{ ptr; _ }) = Alloc.Ext.with_bytes "abcdefg" in
   Ptr.unsafe_set ((Ptr.of_idx [@mode l]) buf Mem.As_bigstring.data) (Mem.of_ptr ptr);
   Ptr.unsafe_set ((Ptr.of_idx [@mode l]) buf Mem.As_bigstring.length) #7L;
   print_s ([%sexp ((buf :> Base_bigstring.t) : Base_bigstring.t)] [@alloc a]);
   [%expect {| abcdefg |}];
   Expect_test_helpers_base.require
     (Stdlib.( <> ) (buf :> Base_bigstring.t) Base_bigstring.empty);
   [%expect {| |}])
  [@nontail]
;;]

let%expect_test "As_bigstring vs bigstring" =
  let orig_buf = Base_bigstring.init 256 ~f:Char.of_int_exn in
  let buf = Base_bigstring.copy orig_buf in
  let () =
    Mem.with_bigstring buf ~f:(fun mem ->
      let len = I64.of_int (Base_bigstring.length buf) in
      let buf' = Mem.As_bigstring.create_local mem ~len in
      (* should equal original *)
      Expect_test_helpers_base.require (Stdlib.( = ) buf (buf' :> Base_bigstring.t));
      Expect_test_helpers_base.require (Stdlib.( = ) orig_buf (buf' :> Base_bigstring.t));
      [%expect {| |}];
      (* should share memory *)
      let stop = Mem.add mem len in
      let mutable mem = mem in
      while Mem.Compare_address.(mem < stop) do
        exclave_
        Mem.magic_set mem (I8.of_i64_trunc I64.O.(#255L - I8.to_i64 (Mem.magic_get mem)));
        mem <- Mem.add mem #1L
      done;
      Expect_test_helpers_base.require (Stdlib.( = ) buf (buf' :> Base_bigstring.t));
      Expect_test_helpers_base.require (Stdlib.( <> ) orig_buf (buf' :> Base_bigstring.t));
      [%expect {| |}])
  in
  (* make sure original memory still accessible *)
  Stdlib.Gc.full_major ();
  Stdlib.Gc.full_major ();
  Expect_test_helpers_base.require
    (String.equal
       (Base_bigstring.to_string buf)
       (String.rev (Base_bigstring.to_string orig_buf)));
  [%expect {| |}]
;;

(* 5. SANITY CHECK SPECIALIZED FUNCTIONS *)

let%expect_test "null / is_null" =
  print_s [%sexp (Mem.to_raw_address Mem.null : i64)];
  [%expect {| 0 |}];
  Expect_test_helpers_base.require (Mem.is_null Mem.null);
  let not_null = Mem.add Mem.null #16L in
  print_s [%sexp (Mem.to_raw_address not_null : i64)];
  [%expect {| 16 |}];
  Expect_test_helpers_base.require (not (Mem.is_null not_null))
;;

let%expect_test "is_aligned" =
  let open I64.O in
  let require_aligned mem ~alignment =
    Expect_test_helpers_base.require (Mem.is_aligned (Mem.create mem) ~alignment)
  in
  let require_not_aligned mem ~alignment =
    Expect_test_helpers_base.require (not (Mem.is_aligned (Mem.create mem) ~alignment))
  in
  let mutable alignment = #2L in
  for _ = 1 to 5 do
    require_aligned alignment ~alignment;
    require_aligned (#101L * alignment) ~alignment;
    require_not_aligned (alignment + #1L) ~alignment;
    require_not_aligned ((#101L * alignment) + #1L) ~alignment;
    require_not_aligned (alignment - #1L) ~alignment;
    require_not_aligned ((#101L * alignment) - #1L) ~alignment;
    alignment <- alignment lsl 1
  done
;;

let%expect_test "to/of ocaml value" =
  let%with #(bytes, _) = Alloc.Ext.with_bytes "a\xFF\xFF" in
  let mem = Mem.Expert.of_ocaml_block_that_never_moves bytes in
  print_s [%sexp (U8.to_char (Mem.get_u8 mem) : char)];
  [%expect {| a |}];
  let mem' = Mem.add mem #1L in
  print_s [%sexp (U16.to_int (Mem.get_u16 mem') : Int.Binary.t)];
  [%expect {| 0b1111_1111_1111_1111 |}];
  Mem.fill mem' ~len:#2L (U8.of_char 'b');
  print_s
    ([%sexp (Mem.Expert.to_ocaml_value_must_be_valid_block mem : bytes)] [@alloc stack]);
  [%expect {| abb |}]
;;

(* Helper to run a test with a bigstring of the given size *)
let with_bigstring_of_size size f =
  let buf = Base_bigstring.create size in
  Base_bigstring.memset buf ~pos:0 ~len:size '\000';
  Mem.with_bigstring buf ~f
;;

(* Hex printing helpers *)
let print_i8_hex n = printf "0x%02x\n" (I8.to_int n land 0xFF)
let print_u8_hex n = printf "0x%02x\n" (U8.to_int n)
let print_i16_hex n = printf "0x%04x\n" (I16.to_int n land 0xFFFF)
let print_u16_hex n = printf "0x%04x\n" (U16.to_int n)
let print_i32_hex n = printf "0x%08x\n" (I32.to_int_trunc n land 0xFFFFFFFF)
let print_u32_hex n = printf "0x%08x\n" (U32.to_int_trunc n land 0xFFFFFFFF)
let print_i64_hex n = printf "0x%016Lx\n" (I64.box n)
let print_u64_hex n = printf "0x%016Lx\n" (U64.to_i64_wrapping n |> I64.box)

let%expect_test "get_i8 and set_i8 - boundary values" =
  let%with mem = with_bigstring_of_size 8 in
  let mem1 = Mem.add mem #1L in
  let mem2 = Mem.add mem #2L in
  (* min: -128, max: 127 *)
  Mem.set_i8 mem I8.min_value;
  Mem.set_i8 mem1 I8.max_value;
  Mem.set_i8 mem2 #0s;
  print_i8_hex (Mem.get_i8 mem);
  [%expect {| 0x80 |}];
  print_i8_hex (Mem.get_i8 mem1);
  [%expect {| 0x7f |}];
  print_i8_hex (Mem.get_i8 mem2);
  [%expect {| 0x00 |}]
;;

let%expect_test "get_u8 and set_u8 - boundary values" =
  let%with mem = with_bigstring_of_size 8 in
  let mem1 = Mem.add mem #1L in
  let mem2 = Mem.add mem #2L in
  (* min: 0, max: 255 *)
  Mem.set_u8 mem U8.min_value;
  Mem.set_u8 mem1 U8.max_value;
  Mem.set_u8 mem2 (U8.of_int_exn 0x7F);
  print_u8_hex (Mem.get_u8 mem);
  [%expect {| 0x00 |}];
  print_u8_hex (Mem.get_u8 mem1);
  [%expect {| 0xff |}];
  print_u8_hex (Mem.get_u8 mem2);
  [%expect {| 0x7f |}]
;;

let%expect_test "get_i16 and set_i16 - boundary values" =
  let%with mem = with_bigstring_of_size 8 in
  let mem2 = Mem.add mem #2L in
  let mem4 = Mem.add mem #4L in
  (* min: -32768, max: 32767 *)
  Mem.set_i16 mem I16.min_value;
  Mem.set_i16 mem2 I16.max_value;
  Mem.set_i16 mem4 #0S;
  print_i16_hex (Mem.get_i16 mem);
  [%expect {| 0x8000 |}];
  print_i16_hex (Mem.get_i16 mem2);
  [%expect {| 0x7fff |}];
  print_i16_hex (Mem.get_i16 mem4);
  [%expect {| 0x0000 |}]
;;

let%expect_test "get_u16 and set_u16 - boundary values" =
  let%with mem = with_bigstring_of_size 8 in
  let mem2 = Mem.add mem #2L in
  let mem4 = Mem.add mem #4L in
  (* min: 0, max: 65535 *)
  Mem.set_u16 mem U16.min_value;
  Mem.set_u16 mem2 U16.max_value;
  Mem.set_u16 mem4 (U16.of_int_exn 0x7FFF);
  print_u16_hex (Mem.get_u16 mem);
  [%expect {| 0x0000 |}];
  print_u16_hex (Mem.get_u16 mem2);
  [%expect {| 0xffff |}];
  print_u16_hex (Mem.get_u16 mem4);
  [%expect {| 0x7fff |}]
;;

let%expect_test "get_i32 and set_i32 - boundary values" =
  let%with mem = with_bigstring_of_size 16 in
  let mem4 = Mem.add mem #4L in
  let mem8 = Mem.add mem #8L in
  (* min: -2147483648, max: 2147483647 *)
  Mem.set_i32 mem I32.min_value;
  Mem.set_i32 mem4 I32.max_value;
  Mem.set_i32 mem8 (I32.of_int_trunc 0);
  print_i32_hex (Mem.get_i32 mem);
  [%expect {| 0x80000000 |}];
  print_i32_hex (Mem.get_i32 mem4);
  [%expect {| 0x7fffffff |}];
  print_i32_hex (Mem.get_i32 mem8);
  [%expect {| 0x00000000 |}]
;;

let%expect_test "get_u32 and set_u32 - boundary values" =
  let%with mem = with_bigstring_of_size 16 in
  let mem4 = Mem.add mem #4L in
  let mem8 = Mem.add mem #8L in
  (* min: 0, max: 4294967295 *)
  Mem.set_u32 mem U32.min_value;
  Mem.set_u32 mem4 U32.max_value;
  Mem.set_u32 mem8 (U32.of_int_exn 0x7FFFFFFF);
  print_u32_hex (Mem.get_u32 mem);
  [%expect {| 0x00000000 |}];
  print_u32_hex (Mem.get_u32 mem4);
  [%expect {| 0xffffffff |}];
  print_u32_hex (Mem.get_u32 mem8);
  [%expect {| 0x7fffffff |}]
;;

let%expect_test "get_i64 and set_i64 - boundary values" =
  let%with mem = with_bigstring_of_size 24 in
  let mem8 = Mem.add mem #8L in
  let mem16 = Mem.add mem #16L in
  (* min: -9223372036854775808, max: 9223372036854775807 *)
  Mem.set_i64 mem I64.min_value;
  Mem.set_i64 mem8 I64.max_value;
  Mem.set_i64 mem16 #0L;
  print_i64_hex (Mem.get_i64 mem);
  [%expect {| 0x8000000000000000 |}];
  print_i64_hex (Mem.get_i64 mem8);
  [%expect {| 0x7fffffffffffffff |}];
  print_i64_hex (Mem.get_i64 mem16);
  [%expect {| 0x0000000000000000 |}]
;;

let%expect_test "get_u64 and set_u64 - boundary values" =
  let%with mem = with_bigstring_of_size 24 in
  let mem8 = Mem.add mem #8L in
  (* min: 0, max: 18446744073709551615 *)
  Mem.set_u64 mem U64.min_value;
  Mem.set_u64 mem8 U64.max_value;
  print_u64_hex (Mem.get_u64 mem);
  [%expect {| 0x0000000000000000 |}];
  print_u64_hex (Mem.get_u64 mem8);
  [%expect {| 0xffffffffffffffff |}]
;;

(* ==================== helper functions ==================== *)

let buf_of_string s = exclave_
  let len = I64.of_int (String.length s) in
  let buf = Buf.alloc_stack ~len in
  Mem.copy_from_string ~src:s ~dst:buf.#mem ~len;
  buf
;;

let mem_of_string s = exclave_ (buf_of_string s).#mem

let create_buf len = exclave_
  let buf = Buf.alloc_stack ~len in
  Mem.fill buf.#mem ~len (U8.of_char '0');
  buf
;;

(* ==================== copy(_non_overlapping) (mem to mem) tests ==================== *)

let%expect_test "memcpy mem to mem" =
  let src = mem_of_string "hello" in
  let dst_buf = Buf.alloc_stack ~len:#5L in
  Mem.copy_nonoverlapping ~src ~dst:dst_buf.#mem ~len:#5L;
  print_endline ((Buf.to_string [@alloc stack]) dst_buf);
  [%expect {| hello |}]
;;

let%expect_test "memcpy mem to mem partial" =
  let src = mem_of_string "abcde" in
  let dst_buf = buf_of_string "AAAAA" in
  let src = Mem.add src #1L in
  let dst = Mem.add dst_buf.#mem #2L in
  Mem.copy_nonoverlapping ~src ~dst ~len:#2L;
  print_endline ((Buf.to_string [@alloc stack]) dst_buf);
  [%expect {| AAbcA |}]
;;

let%expect_test "copy overlapping forward" =
  let buf = buf_of_string "abcdefgh" in
  let src = buf.#mem in
  let dst = Mem.add buf.#mem #2L in
  Mem.copy ~src ~dst ~len:#5L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| ababcdeh |}]
;;

let%expect_test "copy overlapping backward" =
  let buf = buf_of_string "abcdefgh" in
  let src = Mem.add buf.#mem #2L in
  let dst = buf.#mem in
  Mem.copy ~src ~dst ~len:#5L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| cdefgfgh |}]
;;

(* ==================== memcmp tests ==================== *)

let test_memcmp s1 s2 ~pos1 ~pos2 ~len =
  let buf1 = buf_of_string s1 in
  let buf2 = buf_of_string s2 in
  let mem1 = Mem.add buf1.#mem pos1 in
  let mem2 = Mem.add buf2.#mem pos2 in
  I32.to_int_exn (Mem.compare_bytes mem1 mem2 ~len)
;;

let%expect_test "memcmp equal" =
  let result = test_memcmp "hello" "hello" ~pos1:#0L ~pos2:#0L ~len:#5L in
  [%test_result: int] result ~expect:0
;;

let%expect_test "memcmp less" =
  let result = test_memcmp "i am apple" "i am banana" ~pos1:#0L ~pos2:#0L ~len:#5L in
  [%test_result: int] result ~expect:0;
  let result = test_memcmp "i am apple" "i am banana" ~pos1:#0L ~pos2:#0L ~len:#10L in
  [%test_result: bool] (result < 0) ~expect:true
;;

let%expect_test "memcmp greater" =
  let result = test_memcmp "i am zebra" "i am apple" ~pos1:#0L ~pos2:#0L ~len:#5L in
  [%test_result: int] result ~expect:0;
  let result = test_memcmp "i am zebra" "i am apple" ~pos1:#0L ~pos2:#0L ~len:#10L in
  [%test_result: bool] (result > 0) ~expect:true
;;

let%expect_test "memcmp with offset" =
  let result = test_memcmp "xxhello" "yyyhello" ~pos1:#2L ~pos2:#3L ~len:#5L in
  [%test_result: int] result ~expect:0
;;

(* ==================== memset (fill) tests ==================== *)

let%expect_test "fill entire buffer" =
  let buf = create_buf #5L in
  Mem.fill buf.#mem ~len:#5L (U8.of_char '#');
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| ##### |}]
;;

let%expect_test "fill with offset" =
  let buf = create_buf #8L in
  Mem.fill buf.#mem ~len:#8L (U8.of_char '-');
  let mem' = Mem.add buf.#mem #3L in
  Mem.fill mem' ~len:#4L (U8.of_char '#');
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| ---####- |}]
;;

let%expect_test "fill zero length" =
  let buf = create_buf #5L in
  Mem.fill buf.#mem ~len:#5L (U8.of_char '-');
  Mem.fill buf.#mem ~len:#0L (U8.of_char '#');
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| ----- |}]
;;

[%%template
  let%expect_test "fill with zero byte" =
    let buf = create_buf #4L in
    let print_buf () =
      print_s
        ([%sexp ((Buf.to_slice [@mode local]) buf : (U8.t Slice.Ext.t[@kind bits8]))]
        [@alloc stack]) [@nontail]
    in
    print_buf ();
    [%expect {| (48 48 48 48) |}];
    Mem.fill buf.#mem ~len:#4L (U8.of_int_exn 0);
    print_buf ();
    [%expect {| (0 0 0 0) |}]
  ;;]

(* ==================== copy_from_string tests ==================== *)

let%expect_test "copy_from_string full" =
  let buf = create_buf #5L in
  Mem.copy_from_string ~src:"hello" ~dst:buf.#mem ~len:#5L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| hello |}]
;;

let%expect_test "copy_from_string partial" =
  let buf = create_buf #5L in
  let dst = Mem.add buf.#mem #2L in
  Mem.copy_from_string ~src:"hi" ~dst ~len:#2L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| 00hi0 |}]
;;

let%expect_test "copy_from_string zero length" =
  let buf = create_buf #5L in
  Mem.copy_from_string ~src:"hello" ~dst:buf.#mem ~len:#0L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| 00000 |}]
;;

(* ==================== copy_to_bytes tests ==================== *)

let%expect_test "copy_to_bytes full" =
  let mem = mem_of_string "hello" in
  let dst = Bytes.make 5 '\000' in
  Mem.copy_to_bytes ~src:mem ~dst ~len:#5L;
  print_endline (Bytes.to_string dst);
  [%expect {| hello |}]
;;

let%expect_test "copy_to_bytes partial with offset" =
  let mem = mem_of_string "abcde" in
  let src = Mem.add mem #1L in
  let dst = Bytes.make 3 '\000' in
  Mem.copy_to_bytes ~src ~dst ~len:#3L;
  print_endline (Bytes.to_string dst);
  [%expect {| bcd |}]
;;

let%expect_test "copy_to_bytes zero length" =
  let mem = mem_of_string "hello" in
  let dst = Bytes.make 3 'X' in
  Mem.copy_to_bytes ~src:mem ~dst ~len:#0L;
  print_endline (Bytes.to_string dst);
  [%expect {| XXX |}]
;;

let%expect_test "copy_from_string then copy_to_bytes roundtrip" =
  let mem = Mem.alloc_stack ~len:#5L in
  Mem.copy_from_string ~src:"world" ~dst:mem ~len:#5L;
  let dst = Bytes.make 5 '\000' in
  Mem.copy_to_bytes ~src:mem ~dst ~len:#5L;
  print_endline (Bytes.to_string dst);
  [%expect {| world |}]
;;

(* ==================== get_string tests ==================== *)

let%expect_test "get_string" =
  let mem = mem_of_string "hello world" in
  let result = Mem.get_string mem ~len:#5L in
  print_endline result;
  [%expect {| hello |}]
;;

let%expect_test "get_string with offset" =
  let mem = mem_of_string "hello world" in
  let mem' = Mem.add mem #6L in
  let result = Mem.get_string mem' ~len:#5L in
  print_endline result;
  [%expect {| world |}]
;;

let%expect_test "get_string local" =
  let mem = mem_of_string "hello world" in
  let result = (Mem.get_string [@mode stack]) mem ~len:#5L in
  print_endline result;
  [%expect {| hello |}]
;;

let%expect_test "get_bytes" =
  let mem = mem_of_string "hello world" in
  let result = Mem.get_bytes mem ~len:#5L in
  print_s [%sexp (result : bytes)];
  [%expect {| hello |}]
;;

let%expect_test "get_bytes with offset" =
  let mem = mem_of_string "hello world" in
  let mem' = Mem.add mem #6L in
  let result = Mem.get_bytes mem' ~len:#5L in
  print_s [%sexp (result : bytes)];
  [%expect {| world |}]
;;

let%expect_test "get_bytes local" =
  let mem = mem_of_string "hello world" in
  let result = (Mem.get_bytes [@mode stack]) mem ~len:#5L in
  print_s ([%sexp (result : bytes)] [@alloc stack]);
  [%expect {| hello |}]
;;

(* ==================== head-padded string tests ==================== *)

let padding = U8.of_char 'A'

let%expect_test "get_head_padded_fixed_string_local" =
  let mem = mem_of_string "AAAhelloA" in
  let mem' = Mem.add mem #1L in
  let result = (Mem.get_head_padded_fixed_string [@mode stack]) ~padding mem' ~len:#8L in
  print_endline result;
  [%expect {| helloA |}]
;;

let%expect_test "get_head_padded_fixed_string_local no padding" =
  let mem = mem_of_string "hello" in
  let result = (Mem.get_head_padded_fixed_string [@mode stack]) ~padding mem ~len:#5L in
  print_endline result;
  [%expect {| hello |}]
;;

let%expect_test "set_head_padded_fixed_string" =
  let buf = create_buf #13L in
  let mem' = Mem.add buf.#mem #5L in
  Mem.set_head_padded_fixed_string ~padding mem' ~len:#8L ~src:"hello" ~src_len:#5L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| 00000AAAhello |}]
;;

let%expect_test "set_head_padded_fixed_string exact fit" =
  let buf = create_buf #5L in
  Mem.set_head_padded_fixed_string ~padding buf.#mem ~len:#5L ~src:"hello" ~src_len:#5L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| hello |}]
;;

let%expect_test "roundtrip head padded" =
  let buf = create_buf #10L in
  Mem.set_head_padded_fixed_string ~padding buf.#mem ~len:#10L ~src:"12345" ~src_len:#5L;
  let result =
    (Mem.get_head_padded_fixed_string [@mode stack]) ~padding buf.#mem ~len:#10L
  in
  print_endline result;
  [%expect {| 12345 |}]
;;

(* ==================== tail-padded string tests ==================== *)

let%expect_test "get_tail_padded_fixed_string_local" =
  let mem = mem_of_string "AhelloAAAA" in
  let result =
    (Mem.get_tail_padded_fixed_string [@mode stack]) ~padding mem ~len:#8L
    |> String.globalize
  in
  print_endline result;
  [%expect {| Ahello |}]
;;

let%expect_test "get_tail_padded_fixed_string_local no padding" =
  let mem = mem_of_string "hello" in
  let result =
    (Mem.get_tail_padded_fixed_string [@mode stack]) ~padding mem ~len:#5L
    |> String.globalize
  in
  print_endline result;
  [%expect {| hello |}]
;;

let%expect_test "set_tail_padded_fixed_string" =
  let buf = create_buf #13L in
  let mem' = Mem.add buf.#mem #5L in
  Mem.set_tail_padded_fixed_string ~padding mem' ~len:#8L ~src:"hello" ~src_len:#5L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| 00000helloAAA |}]
;;

let%expect_test "set_tail_padded_fixed_string exact fit" =
  let buf = create_buf #5L in
  Mem.set_tail_padded_fixed_string ~padding buf.#mem ~len:#5L ~src:"hello" ~src_len:#5L;
  print_endline ((Buf.to_string [@alloc stack]) buf);
  [%expect {| hello |}]
;;

let%expect_test "roundtrip tail padded" =
  let mem = (create_buf #10L).#mem in
  Mem.set_tail_padded_fixed_string ~padding mem ~len:#10L ~src:"test" ~src_len:#4L;
  let result =
    (Mem.get_tail_padded_fixed_string [@mode stack]) ~padding mem ~len:#10L
    |> String.globalize
  in
  print_endline result;
  [%expect {| test |}]
;;
