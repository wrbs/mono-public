(*$ Ox_kernel_cinaps.Int.(generate0 isize_desc Sig) *)
open Numeric_types

type t = isize

module Conversions : sig @@ portable
  external box : t -> (nativeint[@local_opt]) = "%nativeint_of_nativeint#"
  external unbox : (nativeint[@local_opt]) -> t = "%nativeint#_of_nativeint"
  external of_f64 : f64 -> t = "%nativeint#_of_float#"
  external of_f32 : f32 -> t = "%nativeint#_of_float32#"
  external of_int : int -> t = "%nativeint#_of_int"
  external of_i8 : i8 -> t = "%nativeint#_of_int8#"
  external of_i16 : i16 -> t = "%nativeint#_of_int16#"
  external of_i32 : i32 -> t = "%nativeint#_of_int32#"
  external of_i64 : i64 -> t = "%nativeint#_of_int64#"
  external of_isize : isize -> t = "%identity"
  external to_f64 : t -> f64 = "%float#_of_nativeint#"
  external to_f32 : t -> f32 = "%float32#_of_nativeint#"
  external to_int : t -> int = "%int_of_nativeint#"
  external to_i8 : t -> i8 = "%int8#_of_nativeint#"
  external to_i16 : t -> i16 = "%int16#_of_nativeint#"
  external to_i32 : t -> i32 = "%int32#_of_nativeint#"
  external to_i64 : t -> i64 = "%int64#_of_nativeint#"
  external to_isize : t -> isize = "%identity"
end

module Constants : sig @@ portable
  val zero : t
  val one : t
  val minus_one : t
  val min_value : t
  val max_value : t
  val num_bits : t
end

module May_overflow : sig @@ portable
  external add : t -> t -> t = "%nativeint#_add"
  external succ : t -> t = "%nativeint#_succ"
  external mul : t -> t -> t = "%nativeint#_mul"
  external div : t -> t -> t = "%nativeint#_div"
  external unsafe_div : t -> t -> t = "%nativeint#_unsafe_div"
  external neg : t -> t = "%nativeint#_neg"
  external pred : t -> t = "%nativeint#_pred"
  external sub : t -> t -> t = "%nativeint#_sub"
end

module Never_overflows : sig @@ portable
  external rem : t -> t -> t = "%nativeint#_mod"
  external unsafe_rem : t -> t -> t = "%nativeint#_unsafe_mod"
  external box : t -> (nativeint[@local_opt]) = "%nativeint_of_nativeint#"
  external unbox : (nativeint[@local_opt]) -> t = "%nativeint#_of_nativeint"
  external globalize : t @ local -> t = "%identity"
  external equal : t -> t -> bool = "%nativeint#_equal"
  external equal__local : t @ local -> t @ local -> bool = "%nativeint#_equal"
  external compare : t -> t -> int = "%nativeint#_compare"
  external compare__local : t @ local -> t @ local -> int = "%nativeint#_compare"
  external bit_and : t -> t -> t = "%nativeint#_and"
  external bit_or : t -> t -> t = "%nativeint#_or"
  external bit_xor : t -> t -> t = "%nativeint#_xor"
  external bswap : t -> t = "%nativeint#_bswap"

  external select : bool -> t -> t -> t = "caml_csel_value" "caml_csel_nativeint_unboxed"
  [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

  val popcount : t -> t
  val clz : t -> t
  val ctz : t -> t
  val shift_left : t -> t -> t
  val shift_right_arithmetic : t -> t -> t
  val shift_right_logical : t -> t -> t
end

module O : sig @@ portable
  module May_overflow : sig @@ portable
    external ( + ) : t -> t -> t = "%nativeint#_add"
    external ( * ) : t -> t -> t = "%nativeint#_mul"
    external ( / ) : t -> t -> t = "%nativeint#_div"
    external rem : t -> t -> t = "%nativeint#_mod"
    external ( ~- ) : t -> t = "%nativeint#_neg"
    external ( - ) : t -> t -> t = "%nativeint#_sub"
  end

  module Never_overflows : sig @@ portable
    external ( = ) : t -> t -> bool = "%nativeint#_equal"
    external ( <> ) : t -> t -> bool = "%nativeint#_notequal"
    external ( >= ) : t -> t -> bool = "%nativeint#_greaterequal"
    external ( > ) : t -> t -> bool = "%nativeint#_greaterthan"
    external ( <= ) : t -> t -> bool = "%nativeint#_lessequal"
    external ( < ) : t -> t -> bool = "%nativeint#_lessthan"
    external ( land ) : t -> t -> t = "%nativeint#_and"
    external ( lor ) : t -> t -> t = "%nativeint#_or"
    external ( lxor ) : t -> t -> t = "%nativeint#_xor"
    val ( lsl ) : t -> t -> t
    val ( asr ) : t -> t -> t
    val ( lsr ) : t -> t -> t
  end
end

include module type of struct
  include Constants
  include Conversions
  include May_overflow
  include Never_overflows
end
(*$*)
