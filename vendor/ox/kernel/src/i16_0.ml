(*$ Ox_kernel_cinaps.Int.(generate0 i16_desc Struct) *)
open Numeric_types

type t = i16

module Conversions = struct
  external box : t -> (int16[@local_opt]) @@ portable = "%int16_of_int16#"
  external unbox : (int16[@local_opt]) -> t @@ portable = "%int16#_of_int16"
  external of_f64 : f64 -> t @@ portable = "%int16#_of_float#"
  external of_f32 : f32 -> t @@ portable = "%int16#_of_float32#"
  external of_int : int -> t @@ portable = "%int16#_of_int"
  external of_i8 : i8 -> t @@ portable = "%int16#_of_int8#"
  external of_i16 : i16 -> t @@ portable = "%identity"
  external of_i32 : i32 -> t @@ portable = "%int16#_of_int32#"
  external of_i64 : i64 -> t @@ portable = "%int16#_of_int64#"
  external of_isize : isize -> t @@ portable = "%int16#_of_nativeint#"
  external to_f64 : t -> f64 @@ portable = "%float#_of_int16#"
  external to_f32 : t -> f32 @@ portable = "%float32#_of_int16#"
  external to_int : t -> int @@ portable = "%int_of_int16#"
  external to_i8 : t -> i8 @@ portable = "%int8#_of_int16#"
  external to_i16 : t -> i16 @@ portable = "%identity"
  external to_i32 : t -> i32 @@ portable = "%int32#_of_int16#"
  external to_i64 : t -> i64 @@ portable = "%int64#_of_int16#"
  external to_isize : t -> isize @@ portable = "%nativeint#_of_int16#"
end

module Constants = struct
  let zero = Conversions.unbox Stdlib_stable.Int16.zero
  let one = Conversions.unbox Stdlib_stable.Int16.one
  let minus_one = Conversions.unbox Stdlib_stable.Int16.minus_one
  let min_value = Conversions.unbox Stdlib_stable.Int16.min_int
  let max_value = Conversions.unbox Stdlib_stable.Int16.max_int
  let num_bits = Conversions.of_int 16
end

module May_overflow = struct
  external add : t -> t -> t @@ portable = "%int16#_add"
  external succ : t -> t @@ portable = "%int16#_succ"
  external mul : t -> t -> t @@ portable = "%int16#_mul"
  external div : t -> t -> t @@ portable = "%int16#_div"
  external unsafe_div : t -> t -> t @@ portable = "%int16#_unsafe_div"
  external neg : t -> t @@ portable = "%int16#_neg"
  external pred : t -> t @@ portable = "%int16#_pred"
  external sub : t -> t -> t @@ portable = "%int16#_sub"
end

module Never_overflows = struct
  external rem : t -> t -> t @@ portable = "%int16#_mod"
  external unsafe_rem : t -> t -> t @@ portable = "%int16#_unsafe_mod"
  external box : t -> (int16[@local_opt]) @@ portable = "%int16_of_int16#"
  external unbox : (int16[@local_opt]) -> t @@ portable = "%int16#_of_int16"
  external globalize : t @ local -> t @@ portable = "%identity"
  external equal : t -> t -> bool @@ portable = "%int16#_equal"
  external equal__local : t @ local -> t @ local -> bool @@ portable = "%int16#_equal"
  external compare : t -> t -> int @@ portable = "%int16#_compare"
  external compare__local : t @ local -> t @ local -> int @@ portable = "%int16#_compare"
  external bit_and : t -> t -> t @@ portable = "%int16#_and"
  external bit_or : t -> t -> t @@ portable = "%int16#_or"
  external bit_xor : t -> t -> t @@ portable = "%int16#_xor"
  external bswap : t -> t @@ portable = "%int16#_bswap"

  external select
    :  bool
    -> t
    -> t
    -> t
    @@ portable
    = "caml_csel_value" "caml_csel_int16_untagged"
  [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

  module Intrinsics = struct
    external count_set_bits
      :  t
      -> t
      @@ portable
      = "caml_int16_popcnt" "caml_int16_popcnt_untagged_to_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external count_leading_zeros
      :  t
      -> t
      @@ portable
      = "caml_int16_clz" "caml_int16_clz_untagged_to_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external count_trailing_zeros
      :  t
      -> t
      @@ portable
      = "caml_int16_ctz" "caml_int16_ctz_untagged_to_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external shift_left
      :  t
      -> t
      -> t
      @@ portable
      = "caml_int16_shift_left_by_int16" "caml_int16_shift_left_by_int16_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external shift_right
      :  t
      -> t
      -> t
      @@ portable
      = "caml_int16_shift_right_by_int16" "caml_int16_shift_right_by_int16_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external shift_right_logical
      :  t
      -> t
      -> t
      @@ portable
      = "caml_int16_shift_right_logical_by_int16"
        "caml_int16_shift_right_logical_by_int16_untagged"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
  end

  module Emu = Ocaml_intrinsics_kernel.Emu.Make (struct
      type nonrec t = int16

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
        = "%int16_lsl"

      external shift_right
        :  (t[@local_opt])
        -> int
        -> (t[@local_opt])
        @@ portable
        = "%int16_asr"

      external shift_right_logical
        :  (t[@local_opt])
        -> int
        -> (t[@local_opt])
        @@ portable
        = "%int16_lsr"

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
    external ( + ) : t -> t -> t @@ portable = "%int16#_add"
    external ( * ) : t -> t -> t @@ portable = "%int16#_mul"
    external ( / ) : t -> t -> t @@ portable = "%int16#_div"
    external rem : t -> t -> t @@ portable = "%int16#_mod"
    external ( ~- ) : t -> t @@ portable = "%int16#_neg"
    external ( - ) : t -> t -> t @@ portable = "%int16#_sub"
  end

  module Never_overflows = struct
    external ( = ) : t -> t -> bool @@ portable = "%int16#_equal"
    external ( <> ) : t -> t -> bool @@ portable = "%int16#_notequal"
    external ( >= ) : t -> t -> bool @@ portable = "%int16#_greaterequal"
    external ( > ) : t -> t -> bool @@ portable = "%int16#_greaterthan"
    external ( <= ) : t -> t -> bool @@ portable = "%int16#_lessequal"
    external ( < ) : t -> t -> bool @@ portable = "%int16#_lessthan"
    external ( land ) : t -> t -> t @@ portable = "%int16#_and"
    external ( lor ) : t -> t -> t @@ portable = "%int16#_or"
    external ( lxor ) : t -> t -> t @@ portable = "%int16#_xor"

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
