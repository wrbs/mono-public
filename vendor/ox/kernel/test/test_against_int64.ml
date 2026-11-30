open! Base
open! Ox_kernel
open Base_quickcheck.Export
open Test_against_int64_intf

module Int8 = struct
  type t = int8

  external of_int : int -> int8 = "%int8_of_int"
  external to_int : int8 -> int = "%int_of_int8"

  let sexp_of_t f = [%sexp_of: int] (to_int f)

  let quickcheck_generator =
    Base_quickcheck.Generator.map [%quickcheck.generator: int] ~f:of_int
  ;;

  let compare x y = [%compare: int] (to_int x) (to_int y)
end

module Int16 = struct
  type t = int16

  external of_int : int -> int16 = "%int16_of_int"
  external to_int : int16 -> int = "%int_of_int16"

  let sexp_of_t f = [%sexp_of: int] (to_int f)

  let quickcheck_generator =
    Base_quickcheck.Generator.map [%quickcheck.generator: int] ~f:of_int
  ;;

  let compare x y = [%compare: int] (to_int x) (to_int y)
end

[%%template
[@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

(* Helper functions shared between all the [Test_*] functors. *)
module Helpers (M : Common [@kind k]) = struct
  open M

  let to_int64 t = I64.box (to_i64 t)
  let of_int64_trunc x = of_i64_trunc (I64.unbox x)
  let num_bits_int = Int64.to_int_exn (to_int64 num_bits)
  let min_value_int64 = to_int64 min_value
  let max_value_int64 = to_int64 max_value

  let iter_constants ~f =
    f zero;
    f one;
    f min_value;
    f max_value;
    f num_bits
  ;;

  (* A list of "interesting" values we ensure are always tested *)
  let int64_examples =
    let top_bit_set = Int64.shift_left 1L (num_bits_int - 1) in
    List.map
      ~f:(fun x -> to_int64 (of_int64_trunc x))
      [ to_int64 num_bits
      ; -2L
      ; -1L (* also equal to unsigned max_value *)
      ; 0L (* also equal to unsigned min_value *)
      ; 1L
      ; 2L
      ; top_bit_set (* also equal to signed min_value *)
      ; Int64.( - ) top_bit_set 1L (* also equal to signed max_value *)
      ]
  ;;

  let int64_pair_examples = List.cartesian_product int64_examples int64_examples

  let int64_nonzero_examples =
    List.filter ~f:(fun x -> not (Int64.equal x 0L)) int64_examples
  ;;

  let int64_shift_amount_examples =
    [ 0L; 1L; 2L; 3L; 4L; 5L; 6L; 7L; Int64.( - ) (to_int64 num_bits) 1L ]
  ;;

  let iter_shift_amount_examples ~f =
    List.iter int64_shift_amount_examples ~f:(fun x -> f (of_int64_trunc x))
  ;;

  (* QuickCheck generators and modules *)

  let gen_in_range =
    Base_quickcheck.Generator.int64_inclusive min_value_int64 max_value_int64
  ;;

  let gen_nonzero_in_range =
    Base_quickcheck.Generator.filter gen_in_range ~f:(fun x -> not (Int64.equal x 0L))
  ;;

  module Int64_in_range = struct
    type t = (int64[@quickcheck.generator gen_in_range]) [@@deriving quickcheck, sexp_of]
  end

  module Nonzero_int64_in_range = struct
    type t = (int64[@quickcheck.generator gen_nonzero_in_range])
    [@@deriving quickcheck, sexp_of]
  end

  module Int64_pair_in_range = struct
    type t = Int64_in_range.t * Int64_in_range.t [@@deriving quickcheck, sexp_of]
  end

  (** Low [num_bits] bits of an [int64], zero-extended. Helpful when emulating an N-bit
      integer with an [int64]. *)
  let bits =
    let mask =
      if num_bits_int >= 64
      then -1L
      else Int64.( - ) (Int64.shift_left 1L num_bits_int) 1L
    in
    fun x -> Int64.bit_and x mask
  ;;

  let require_equal_bits ~(here : [%call_pos]) expected actual =
    [%test_eq: int64] ~here:[ here ] (bits expected) (bits actual)
  ;;

  let check_binary_alias ~op ~op_named =
    iter_constants ~f:(fun xt ->
      iter_constants ~f:(fun yt ->
        require_equal_bits (to_int64 (op_named xt yt)) (to_int64 (op xt yt))))
  ;;

  let check_binary_alias_no_zero_rhs ~op ~op_named =
    iter_constants ~f:(fun xt ->
      iter_constants ~f:(fun yt ->
        if not (Int64.equal (to_int64 yt) 0L)
        then require_equal_bits (to_int64 (op_named xt yt)) (to_int64 (op xt yt))))
  ;;

  let check_binary_alias_bool ~op ~op_named =
    iter_constants ~f:(fun xt ->
      iter_constants ~f:(fun yt -> [%test_eq: bool] (op_named xt yt) (op xt yt)))
  ;;

  let check_shift_alias ~op ~op_named =
    iter_constants ~f:(fun x ->
      iter_shift_amount_examples ~f:(fun k ->
        require_equal_bits (to_int64 (op_named x k)) (to_int64 (op x k))))
  ;;

  let test_unary ~op ~reference =
    Base_quickcheck.Test.run_exn
      ~examples:int64_examples
      (module Int64_in_range)
      ~f:(fun x ->
        let actual = to_int64 (op (of_int64_trunc x)) in
        let expected = reference x in
        require_equal_bits expected actual)
  ;;

  let test_binary ~op ~reference =
    Base_quickcheck.Test.run_exn
      ~examples:int64_pair_examples
      (module Int64_pair_in_range)
      ~f:(fun (x, y) ->
        let actual = to_int64 (op (of_int64_trunc x) (of_int64_trunc y)) in
        let expected = reference x y in
        require_equal_bits expected actual)
  ;;

  let test_binary_bool ~op ~reference =
    Base_quickcheck.Test.run_exn
      ~examples:int64_pair_examples
      (module Int64_pair_in_range)
      ~f:(fun (x, y) ->
        let actual = op (of_int64_trunc x) (of_int64_trunc y) in
        let expected = reference x y in
        [%test_eq: bool] expected actual)
  ;;

  (** Used to test [unsafe_div] / [unsafe_rem] *)
  let test_binary_no_zero_rhs ~op ~reference =
    Base_quickcheck.Test.run_exn
      ~examples:(List.cartesian_product int64_examples int64_nonzero_examples)
      (module struct
        type t = Int64_in_range.t * Nonzero_int64_in_range.t
        [@@deriving quickcheck, sexp_of]
      end)
      ~f:(fun (x, y) ->
        let actual = to_int64 (op (of_int64_trunc x) (of_int64_trunc y)) in
        let expected = reference x y in
        require_equal_bits expected actual)
  ;;

  (** Used to test [div] / [rem] *)
  let test_binary_raise_on_zero_rhs ~op ~reference =
    test_binary_no_zero_rhs ~op ~reference;
    let zero = of_int64_trunc 0L in
    let require_raises xt =
      match to_int64 (op xt zero) with
      | (_ : int64) ->
        raise_s
          [%message "expected [Division_by_zero] on zero rhs" ~lhs:(to_int64 xt : int64)]
      | exception Division_by_zero -> ()
      | exception exn ->
        raise_s
          [%message
            "expected [Division_by_zero] on zero rhs"
              ~lhs:(to_int64 xt : int64)
              (exn : exn)]
    in
    Base_quickcheck.Test.run_exn
      ~examples:int64_examples
      (module Int64_in_range)
      ~f:(fun x -> require_raises (of_int64_trunc x))
  ;;

  let test_binary_int_sign ~op ~reference =
    Base_quickcheck.Test.run_exn
      ~examples:int64_pair_examples
      (module Int64_pair_in_range)
      ~f:(fun (x, y) ->
        let actual = op (of_int64_trunc x) (of_int64_trunc y) in
        let expected = reference x y in
        [%test_eq: Sign.t] (Int.sign expected) (Int.sign actual))
  ;;

  let test_shift ~op ~reference =
    Base_quickcheck.Test.run_exn
      ~examples:(List.cartesian_product int64_examples int64_shift_amount_examples)
      (module struct
        type t = Int64_in_range.t * Int64_in_range.t [@@deriving quickcheck, sexp_of]
      end)
      ~f:(fun (x, k) ->
        let kt = of_int64_trunc k in
        let actual = to_int64 (op (of_int64_trunc x) kt) in
        let expected = reference x (Int.( % ) (Int64.to_int_exn k) num_bits_int) in
        require_equal_bits expected actual)
  ;;

  let ref_shift_right_logical x k = Int64.shift_right_logical (bits x) k
end

module Test_sign_agnostic (M : Sign_agnostic [@kind k]) = struct
  include M
  include functor Helpers [@kind k]

  let ref_popcount x = Int64.popcount (bits x)
  let ref_clz x = Int64.( - ) (Int64.clz (bits x)) (Int64.of_int (64 - num_bits_int))

  let ref_ctz x =
    let masked = bits x in
    if Int64.equal masked 0L then Int64.of_int num_bits_int else Int64.ctz masked
  ;;

  let ref_bswap x =
    match num_bits_int with
    | 8 -> bits x
    | 16 -> Int64.bswap16 (bits x)
    | 32 -> Int64.bswap32 (bits x)
    | 64 -> Int64.bswap64 (bits x)
    | n -> raise_s [%message "bswap reference not implemented" (n : int)]
  ;;

  let%test_unit "constants" =
    require_equal_bits 0L (to_int64 zero);
    require_equal_bits 1L (to_int64 one);
    (* Derive [num_bits] independently by counting doublings of [one] until it wraps back
       to [zero], so the check doesn't route through [num_bits] itself. *)
    let rec count_doublings x n =
      if equal x zero then n else count_doublings (Wrapping.add x x) (n + 1)
    in
    [%test_eq: int] (count_doublings one 0) (Int64.to_int_exn (to_int64 num_bits))
  ;;

  let%test_unit "constants round trip through to i64" =
    iter_constants ~f:(fun t ->
      let x = to_int64 t in
      require_equal_bits x (to_int64 (of_int64_trunc x)))
  ;;

  let%test_unit "arithmetic" =
    test_binary ~op:Wrapping.add ~reference:Int64.( + );
    test_unary ~op:Wrapping.succ ~reference:Int64.succ;
    test_binary ~op:Wrapping.mul ~reference:Int64.( * );
    test_unary ~op:Wrapping.pred ~reference:Int64.pred;
    test_binary ~op:Wrapping.sub ~reference:Int64.( - )
  ;;

  let%test_unit "O aliases" =
    check_binary_alias_bool ~op:O.( = ) ~op_named:equal;
    check_binary_alias ~op:O.( land ) ~op_named:bit_and;
    check_binary_alias ~op:O.( lor ) ~op_named:bit_or;
    check_binary_alias ~op:O.( lxor ) ~op_named:bit_xor;
    check_shift_alias ~op:O.( lsl ) ~op_named:shift_left;
    check_binary_alias ~op:Wrapping.O.( + ) ~op_named:Wrapping.add;
    check_binary_alias ~op:Wrapping.O.( * ) ~op_named:Wrapping.mul;
    check_binary_alias ~op:Wrapping.O.( - ) ~op_named:Wrapping.sub;
    check_binary_alias_no_zero_rhs ~op:Wrapping.O.( / ) ~op_named:Wrapping.div;
    check_binary_alias_no_zero_rhs ~op:Wrapping.O.rem ~op_named:Wrapping.rem
  ;;

  let%test_unit "equal/not_equal" =
    test_binary_bool ~op:equal ~reference:Int64.equal;
    test_binary_bool ~op:equal__local ~reference:Int64.equal;
    test_binary_bool ~op:O.( <> ) ~reference:(fun x y -> not (Int64.equal x y))
  ;;

  let%test_unit "globalize is identity" =
    test_unary ~op:(fun t -> globalize t) ~reference:Fn.id
  ;;

  let%test_unit "shifts" = test_shift ~op:shift_left ~reference:Int64.shift_left

  let%test_unit "bitwise/and/or/xor" =
    test_binary ~op:bit_and ~reference:Int64.bit_and;
    test_binary ~op:bit_or ~reference:Int64.bit_or;
    test_binary ~op:bit_xor ~reference:Int64.bit_xor
  ;;

  let%test_unit "bswap" = test_unary ~op:bswap ~reference:ref_bswap

  let%test_unit "select" =
    Base_quickcheck.Test.run_exn
      ~examples:(List.cartesian_product Bool.all int64_pair_examples)
      (module struct
        type t = bool * (Int64_in_range.t * Int64_in_range.t)
        [@@deriving quickcheck, sexp_of]
      end)
      ~f:(fun (b, (x, y)) ->
        let actual = to_int64 (select b (of_int64_trunc x) (of_int64_trunc y)) in
        let expected = if b then x else y in
        require_equal_bits expected actual)
  ;;

  let%test_unit "popcount/clz/ctz" =
    test_unary ~op:popcount ~reference:ref_popcount;
    test_unary ~op:clz ~reference:ref_clz;
    [%test_eq: int64] (to_int64 (clz zero)) (to_int64 num_bits);
    [%test_eq: int64] (to_int64 (clz (Sys.opaque_identity zero))) (to_int64 num_bits);
    test_unary ~op:ctz ~reference:ref_ctz;
    [%test_eq: int64] (to_int64 (ctz zero)) (to_int64 num_bits);
    [%test_eq: int64] (to_int64 (ctz (Sys.opaque_identity zero))) (to_int64 num_bits)
  ;;
end

module Test_signed (M : Signed [@kind k]) = struct
  include M
  include functor Helpers [@kind k]

  let%test_unit "constants" =
    require_equal_bits (Int64.shift_left 1L (num_bits_int - 1)) (to_int64 min_value);
    require_equal_bits (Int64.shift_right_logical (bits (-1L)) 1) (to_int64 max_value);
    require_equal_bits (-1L) (to_int64 minus_one)
  ;;

  let%test_unit "neg" = test_unary ~op:Wrapping.neg ~reference:Int64.neg

  let%test_unit "signed div/rem" =
    test_binary_raise_on_zero_rhs ~op:Wrapping.div ~reference:Int64.( / );
    test_binary_raise_on_zero_rhs ~op:Wrapping.rem ~reference:Int64.rem;
    test_binary_no_zero_rhs ~op:Wrapping.unsafe_div ~reference:Int64.( / );
    test_binary_no_zero_rhs ~op:Wrapping.unsafe_rem ~reference:Int64.rem
  ;;

  let%test_unit "signed compare" =
    test_binary_int_sign ~op:compare ~reference:Int64.compare;
    test_binary_int_sign ~op:compare__local ~reference:Int64.compare
  ;;

  let%test_unit "signed comparisons" =
    test_binary_bool ~op:O.( >= ) ~reference:Int64.( >= );
    test_binary_bool ~op:O.( > ) ~reference:Int64.( > );
    test_binary_bool ~op:O.( <= ) ~reference:Int64.( <= );
    test_binary_bool ~op:O.( < ) ~reference:Int64.( < )
  ;;

  let%test_unit "shift right" =
    test_shift ~op:shift_right_arithmetic ~reference:Int64.shift_right;
    test_shift ~op:shift_right_logical ~reference:ref_shift_right_logical
  ;;

  let%test_unit "O aliases" =
    check_shift_alias ~op:O.( asr ) ~op_named:shift_right_arithmetic;
    check_shift_alias ~op:O.( lsr ) ~op_named:shift_right_logical
  ;;
end

module Test_unsigned (M : Unsigned [@kind k]) = struct
  include M
  include functor Helpers [@kind k]

  let%test_unit "constants" =
    require_equal_bits 0L (to_int64 min_value);
    require_equal_bits (-1L) (to_int64 max_value)
  ;;

  let%test_unit "unsigned div/rem" =
    test_binary_raise_on_zero_rhs ~op:Wrapping.div ~reference:Stdlib.Int64.unsigned_div;
    test_binary_raise_on_zero_rhs ~op:Wrapping.rem ~reference:Stdlib.Int64.unsigned_rem;
    test_binary_no_zero_rhs ~op:Wrapping.unsafe_div ~reference:Stdlib.Int64.unsigned_div;
    test_binary_no_zero_rhs ~op:Wrapping.unsafe_rem ~reference:Stdlib.Int64.unsigned_rem
  ;;

  let%test_unit "unsigned compare" =
    test_binary_int_sign ~op:compare ~reference:Stdlib.Int64.unsigned_compare;
    test_binary_int_sign ~op:compare__local ~reference:Stdlib.Int64.unsigned_compare
  ;;

  let%test_unit "unsigned comparisons" =
    test_binary_bool ~op:O.( >= ) ~reference:(fun x y ->
      Stdlib.Int64.unsigned_compare x y >= 0);
    test_binary_bool ~op:O.( > ) ~reference:(fun x y ->
      Stdlib.Int64.unsigned_compare x y > 0);
    test_binary_bool ~op:O.( <= ) ~reference:(fun x y ->
      Stdlib.Int64.unsigned_compare x y <= 0);
    test_binary_bool ~op:O.( < ) ~reference:(fun x y ->
      Stdlib.Int64.unsigned_compare x y < 0)
  ;;

  let%test_unit "shift right" =
    test_shift ~op:shift_right ~reference:ref_shift_right_logical
  ;;

  let%test_unit "O aliases" = check_shift_alias ~op:O.( lsr ) ~op_named:shift_right
end

module Test_conversions (M : Conversions [@kind k]) = struct
  include M
  include functor Helpers [@kind k]

  (* Conversion tests. *)

  let make_test_m (type a) ~sexp_of ~gen : (module Base_quickcheck.Test.S with type t = a)
    =
    (module struct
      type t = a

      let quickcheck_generator = gen
      let quickcheck_shrinker = Base_quickcheck.Shrinker.atomic
      let sexp_of_t = sexp_of
    end)
  ;;

  let test_of ~op ~to_int64 ~gen ~sexp_of =
    Base_quickcheck.Test.run_exn (make_test_m ~gen ~sexp_of) ~f:(fun src ->
      let actual = M.to_i64 (op src) |> I64.box in
      let expected = to_int64 src in
      require_equal_bits expected actual)
  ;;

  module type Test_eq = sig
    type t [@@deriving compare, sexp_of]
  end

  let test_to (type a) ~op ~of_int64 (module M : Test_eq with type t = a) =
    Base_quickcheck.Test.run_exn
      ~examples:int64_examples
      (module Int64_in_range)
      ~f:(fun x ->
        let t = of_int64_trunc x in
        let actual = op t in
        let expected = of_int64 (to_int64 t) in
        [%test_eq: M.t] actual expected)
  ;;

  let%template test_round_trip
    (type a)
    ~to_
    ~of_
    ~gen
    ~sexp_of
    ~box
    ~unbox
    (module M : Test_eq with type t = a)
    =
    (* For conversions that don't change signedness, either [to_ >> of_] or [of_ >> to_]
       should roundtrip. We check if [max_value] roundtrips to determine which case we are
       in. *)
    if equal (of_ (to_ max_value)) max_value
    then
      Base_quickcheck.Test.run_exn
        ~examples:int64_examples
        (module Int64_in_range)
        ~f:(fun x ->
          let t = of_int64_trunc x in
          require_equal_bits x (to_int64 (of_ (to_ t))))
    else
      Base_quickcheck.Test.run_exn (make_test_m ~gen ~sexp_of) ~f:(fun x ->
        let t = unbox x in
        [%test_eq: M.t] x (box (to_ (of_ t))))
  [@@kind k = (bits8, bits16, bits32, bits64, word)]
  ;;

  let%test_unit "int conversions" =
    test_of
      ~op:For_testing.of_int
      ~to_int64:Int64.of_int
      ~gen:[%quickcheck.generator: int]
      ~sexp_of:[%sexp_of: int];
    test_to ~op:For_testing.to_int ~of_int64:Int64.to_int_exn (module Int);
    (test_round_trip [@kind bits8])
      ~to_:For_testing.to_i8
      ~of_:For_testing.of_i8
      ~gen:[%quickcheck.generator: Int8.t]
      ~sexp_of:[%sexp_of: Int8.t]
      ~box:I8.box
      ~unbox:I8.unbox
      (module Int8);
    (test_round_trip [@kind bits16])
      ~to_:For_testing.to_i16
      ~of_:For_testing.of_i16
      ~gen:[%quickcheck.generator: Int16.t]
      ~sexp_of:[%sexp_of: Int16.t]
      ~box:I16.box
      ~unbox:I16.unbox
      (module Int16);
    (test_round_trip [@kind bits32])
      ~to_:For_testing.to_i32
      ~of_:For_testing.of_i32
      ~gen:[%quickcheck.generator: int32]
      ~sexp_of:[%sexp_of: int32]
      ~box:I32.box
      ~unbox:I32.unbox
      (module Int32);
    (test_round_trip [@kind bits64])
      ~to_:For_testing.to_i64
      ~of_:For_testing.of_i64
      ~gen:[%quickcheck.generator: int64]
      ~sexp_of:[%sexp_of: int64]
      ~box:I64.box
      ~unbox:I64.unbox
      (module Int64);
    (test_round_trip [@kind word])
      ~to_:For_testing.to_isize
      ~of_:For_testing.of_isize
      ~gen:[%quickcheck.generator: nativeint]
      ~sexp_of:[%sexp_of: nativeint]
      ~box:Isize.box
      ~unbox:Isize.unbox
      (module Nativeint)
  ;;

  let%test_unit "float conversions" =
    let of_float x = For_testing.of_f64 (F64.unbox x) in
    let to_float x = F64.box (For_testing.to_f64 x) in
    test_of
      ~op:of_float
      ~to_int64:Int64.of_float_unchecked
      ~gen:
        (Base_quickcheck.Generator.float_inclusive
           (to_float min_value)
           (to_float max_value))
      ~sexp_of:[%sexp_of: float];
    test_to ~op:to_float ~of_int64:Int64.to_float (module Float);
    let of_float32 x = For_testing.of_f32 (F32.unbox x) in
    let to_float32 x = F32.box (For_testing.to_f32 x) in
    test_of
      ~op:of_float32
      ~to_int64:(fun f -> Int64.of_float_unchecked (Float32.to_float f))
      ~gen:
        (Base_quickcheck.Generator.map
           ~f:Float32.of_float
           (Base_quickcheck.Generator.float_inclusive
              (to_float min_value)
              (to_float max_value)))
      ~sexp_of:[%sexp_of: Float32.t];
    test_to ~op:to_float32 ~of_int64:Float32.of_int64 (module Float32)
  ;;
end]
