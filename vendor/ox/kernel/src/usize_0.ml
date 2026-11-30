(*$ Ox_kernel_cinaps.Int.(generate0 usize_desc Struct) *)
open Numeric_types

type t = usize

module Conversions = struct
  external of_isize : isize -> t @@ portable = "%identity"
  external to_isize : t -> isize @@ portable = "%identity"
end

module Constants = struct
  let zero = Conversions.of_isize Isize_0.Constants.zero
  let one = Conversions.of_isize Isize_0.Constants.one
  let min_value = Conversions.of_isize Isize_0.Constants.zero
  let max_value = Conversions.of_isize Isize_0.Constants.minus_one
  let num_bits = Conversions.of_isize Isize_0.Constants.num_bits
end

module May_overflow_past_max_int = struct
  external add : t -> t -> t @@ portable = "%nativeint#_add"
  external succ : t -> t @@ portable = "%nativeint#_succ"
  external mul : t -> t -> t @@ portable = "%nativeint#_mul"
end

module May_overflow_past_min_int = struct
  external pred : t -> t @@ portable = "%nativeint#_pred"
  external sub : t -> t -> t @@ portable = "%nativeint#_sub"
end

module Never_overflows = struct
  external div : t -> t -> t @@ portable = "%nativeint#_unsigned_div"
  external rem : t -> t -> t @@ portable = "%nativeint#_unsigned_mod"
  external unsafe_div : t -> t -> t @@ portable = "%nativeint#_unsafe_unsigned_div"
  external unsafe_rem : t -> t -> t @@ portable = "%nativeint#_unsafe_unsigned_mod"
  external globalize : t @ local -> t @@ portable = "%identity"
  external equal : t -> t -> bool @@ portable = "%nativeint#_equal"
  external equal__local : t @ local -> t @ local -> bool @@ portable = "%nativeint#_equal"
  external compare : t -> t -> int @@ portable = "%nativeint#_unsigned_compare"

  external compare__local
    :  t @ local
    -> t @ local
    -> int
    @@ portable
    = "%nativeint#_unsigned_compare"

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

  let[@inline always] popcount n =
    let n = Conversions.to_isize n in
    Conversions.of_isize (Isize_0.Never_overflows.popcount n)
  ;;

  let[@inline always] clz n =
    let n = Conversions.to_isize n in
    Conversions.of_isize (Isize_0.Never_overflows.clz n)
  ;;

  let[@inline always] ctz n =
    let n = Conversions.to_isize n in
    Conversions.of_isize (Isize_0.Never_overflows.ctz n)
  ;;

  let[@inline always] shift_left n m =
    let n = Conversions.to_isize n in
    let m = Conversions.to_isize m in
    Conversions.of_isize (Isize_0.Never_overflows.shift_left n m)
  ;;

  let[@inline always] shift_right n m =
    let n = Conversions.to_isize n in
    let m = Conversions.to_isize m in
    Conversions.of_isize (Isize_0.Never_overflows.shift_right_logical n m)
  ;;
end

module O = struct
  module May_overflow_past_max_int = struct
    external ( + ) : t -> t -> t @@ portable = "%nativeint#_add"
    external ( * ) : t -> t -> t @@ portable = "%nativeint#_mul"
  end

  module May_overflow_past_min_int = struct
    external ( - ) : t -> t -> t @@ portable = "%nativeint#_sub"
  end

  module Never_overflows = struct
    external ( / ) : t -> t -> t @@ portable = "%nativeint#_unsigned_div"
    external rem : t -> t -> t @@ portable = "%nativeint#_unsigned_mod"
    external ( = ) : t -> t -> bool @@ portable = "%nativeint#_equal"
    external ( <> ) : t -> t -> bool @@ portable = "%nativeint#_notequal"
    external ( >= ) : t -> t -> bool @@ portable = "%nativeint#_unsigned_greaterequal"
    external ( > ) : t -> t -> bool @@ portable = "%nativeint#_unsigned_greaterthan"
    external ( <= ) : t -> t -> bool @@ portable = "%nativeint#_unsigned_lessequal"
    external ( < ) : t -> t -> bool @@ portable = "%nativeint#_unsigned_lessthan"
    external ( land ) : t -> t -> t @@ portable = "%nativeint#_and"
    external ( lor ) : t -> t -> t @@ portable = "%nativeint#_or"
    external ( lxor ) : t -> t -> t @@ portable = "%nativeint#_xor"

    let ( lsl ) = Never_overflows.shift_left
    let ( lsr ) = Never_overflows.shift_right
  end
end

include Constants
include Conversions
include May_overflow_past_max_int
include May_overflow_past_min_int
include Never_overflows

(*$*)
