(*$ Ox_kernel_cinaps.Int.(generate0 isize_desc Struct) *)
open Numeric_types

type t = isize

module Conversions = struct
  external box : t -> (nativeint[@local_opt]) @@ portable = "%nativeint_of_nativeint#"
  external unbox : (nativeint[@local_opt]) -> t @@ portable = "%nativeint#_of_nativeint"
  external of_f64 : f64 -> t @@ portable = "%nativeint#_of_float#"
  external of_f32 : f32 -> t @@ portable = "%nativeint#_of_float32#"
  external of_int : int -> t @@ portable = "%nativeint#_of_int"
  external of_i8 : i8 -> t @@ portable = "%nativeint#_of_int8#"
  external of_i16 : i16 -> t @@ portable = "%nativeint#_of_int16#"
  external of_i32 : i32 -> t @@ portable = "%nativeint#_of_int32#"
  external of_i64 : i64 -> t @@ portable = "%nativeint#_of_int64#"
  external of_isize : isize -> t @@ portable = "%identity"
  external to_f64 : t -> f64 @@ portable = "%float#_of_nativeint#"
  external to_f32 : t -> f32 @@ portable = "%float32#_of_nativeint#"
  external to_int : t -> int @@ portable = "%int_of_nativeint#"
  external to_i8 : t -> i8 @@ portable = "%int8#_of_nativeint#"
  external to_i16 : t -> i16 @@ portable = "%int16#_of_nativeint#"
  external to_i32 : t -> i32 @@ portable = "%int32#_of_nativeint#"
  external to_i64 : t -> i64 @@ portable = "%int64#_of_nativeint#"
  external to_isize : t -> isize @@ portable = "%identity"
end

module Constants = struct
  let zero = Conversions.unbox Nativeint.zero
  let one = Conversions.unbox Nativeint.one
  let minus_one = Conversions.unbox Nativeint.minus_one
  let min_value = Conversions.unbox Nativeint.min_int
  let max_value = Conversions.unbox Nativeint.max_int
  let num_bits = Conversions.of_int Nativeint.size
end

module May_overflow = struct
  external add : t -> t -> t @@ portable = "%nativeint#_add"
  external succ : t -> t @@ portable = "%nativeint#_succ"
  external mul : t -> t -> t @@ portable = "%nativeint#_mul"
  external div : t -> t -> t @@ portable = "%nativeint#_div"
  external unsafe_div : t -> t -> t @@ portable = "%nativeint#_unsafe_div"
  external neg : t -> t @@ portable = "%nativeint#_neg"
  external pred : t -> t @@ portable = "%nativeint#_pred"
  external sub : t -> t -> t @@ portable = "%nativeint#_sub"
end

module Never_overflows = struct
  external rem : t -> t -> t @@ portable = "%nativeint#_mod"
  external unsafe_rem : t -> t -> t @@ portable = "%nativeint#_unsafe_mod"
  external box : t -> (nativeint[@local_opt]) @@ portable = "%nativeint_of_nativeint#"
  external unbox : (nativeint[@local_opt]) -> t @@ portable = "%nativeint#_of_nativeint"
  external globalize : t @ local -> t @@ portable = "%identity"
  external equal : t -> t -> bool @@ portable = "%nativeint#_equal"
  external equal__local : t @ local -> t @ local -> bool @@ portable = "%nativeint#_equal"
  external compare : t -> t -> int @@ portable = "%nativeint#_compare"

  external compare__local
    :  t @ local
    -> t @ local
    -> int
    @@ portable
    = "%nativeint#_compare"

  external bit_and : t -> t -> t @@ portable = "%nativeint#_and"
  external bit_or : t -> t -> t @@ portable = "%nativeint#_or"
  external bit_xor : t -> t -> t @@ portable = "%nativeint#_xor"
  external bswap : t -> t @@ portable = "%nativeint#_bswap"

  external select
    :  bool
    -> t
    -> t
    -> t
    @@ portable
    = "caml_csel_value" "caml_csel_nativeint_unboxed"
  [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

  module Intrinsics = struct
    external count_set_bits
      :  t
      -> t
      @@ portable
      = "caml_nativeint_popcnt" "caml_nativeint_popcnt_unboxed_to_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external count_leading_zeros
      :  t
      -> t
      @@ portable
      = "caml_nativeint_clz" "caml_nativeint_clz_unboxed_to_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external count_trailing_zeros
      :  t
      -> t
      @@ portable
      = "caml_nativeint_ctz" "caml_nativeint_ctz_unboxed_to_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external shift_left
      :  t
      -> t
      -> t
      @@ portable
      = "caml_nativeint_shift_left_by_nativeint"
        "caml_nativeint_shift_left_by_nativeint_unboxed"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external shift_right
      :  t
      -> t
      -> t
      @@ portable
      = "caml_nativeint_shift_right_by_nativeint"
        "caml_nativeint_shift_right_by_nativeint_unboxed"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external shift_right_logical
      :  t
      -> t
      -> t
      @@ portable
      = "caml_nativeint_shift_right_logical_by_nativeint"
        "caml_nativeint_shift_right_logical_by_nativeint_unboxed"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
  end

  module Emu = Ocaml_intrinsics_kernel.Emu.Make (struct
      type nonrec t = nativeint

      let logand x y = box (bit_and (unbox x) (unbox y))
      let zero = box Constants.zero
      let one = box Constants.one
      let equal x y = equal (unbox x) (unbox y)
      let compare x y = compare (unbox x) (unbox y)

      external shift_left
        :  (t[@local_opt])
        -> int
        -> (t[@local_opt])
        @@ portable
        = "%nativeint_lsl"

      external shift_right
        :  (t[@local_opt])
        -> int
        -> (t[@local_opt])
        @@ portable
        = "%nativeint_asr"

      external shift_right_logical
        :  (t[@local_opt])
        -> int
        -> (t[@local_opt])
        @@ portable
        = "%nativeint_lsr"

      let bitwidth = box Constants.num_bits
      let to_int x = Conversions.to_int (unbox x)
      let of_int x = box (Conversions.of_int x)
    end)

  let[@inline always] popcount n =
    match Ocaml_intrinsics_kernel.Common.available #() with
    | true -> Intrinsics.count_set_bits n
    | false -> unbox (Emu.count_set_bits (box n))
  ;;

  let[@inline always] clz n =
    match Ocaml_intrinsics_kernel.Common.available #() with
    | true -> Intrinsics.count_leading_zeros n
    | false -> unbox (Emu.count_leading_zeros (box n))
  ;;

  let[@inline always] ctz n =
    match Ocaml_intrinsics_kernel.Common.available #() with
    | true -> Intrinsics.count_trailing_zeros n
    | false -> unbox (Emu.count_trailing_zeros (box n))
  ;;

  let[@inline always] shift_left n m =
    match Ocaml_intrinsics_kernel.Common.available #() with
    | true -> Intrinsics.shift_left n m
    | false -> unbox (Emu.shift_left (box n) (box m))
  ;;

  let[@inline always] shift_right_arithmetic n m =
    match Ocaml_intrinsics_kernel.Common.available #() with
    | true -> Intrinsics.shift_right n m
    | false -> unbox (Emu.shift_right (box n) (box m))
  ;;

  let[@inline always] shift_right_logical n m =
    match Ocaml_intrinsics_kernel.Common.available #() with
    | true -> Intrinsics.shift_right_logical n m
    | false -> unbox (Emu.shift_right_logical (box n) (box m))
  ;;
end

module O = struct
  module May_overflow = struct
    external ( + ) : t -> t -> t @@ portable = "%nativeint#_add"
    external ( * ) : t -> t -> t @@ portable = "%nativeint#_mul"
    external ( / ) : t -> t -> t @@ portable = "%nativeint#_div"
    external rem : t -> t -> t @@ portable = "%nativeint#_mod"
    external ( ~- ) : t -> t @@ portable = "%nativeint#_neg"
    external ( - ) : t -> t -> t @@ portable = "%nativeint#_sub"
  end

  module Never_overflows = struct
    external ( = ) : t -> t -> bool @@ portable = "%nativeint#_equal"
    external ( <> ) : t -> t -> bool @@ portable = "%nativeint#_notequal"
    external ( >= ) : t -> t -> bool @@ portable = "%nativeint#_greaterequal"
    external ( > ) : t -> t -> bool @@ portable = "%nativeint#_greaterthan"
    external ( <= ) : t -> t -> bool @@ portable = "%nativeint#_lessequal"
    external ( < ) : t -> t -> bool @@ portable = "%nativeint#_lessthan"
    external ( land ) : t -> t -> t @@ portable = "%nativeint#_and"
    external ( lor ) : t -> t -> t @@ portable = "%nativeint#_or"
    external ( lxor ) : t -> t -> t @@ portable = "%nativeint#_xor"

    let ( lsl ) = Never_overflows.shift_left
    let ( asr ) = Never_overflows.shift_right_arithmetic
    let ( lsr ) = Never_overflows.shift_right_logical
  end
end

include Constants
include Conversions
include May_overflow
include Never_overflows

(*$*)
