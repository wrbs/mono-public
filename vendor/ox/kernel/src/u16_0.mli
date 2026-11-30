(*$ Ox_kernel_cinaps.Int.(generate0 u16_desc Sig) *)
open Numeric_types

type t = u16

module Conversions : sig @@ portable
  external of_i16 : i16 -> t = "%identity"
  external to_i16 : t -> i16 = "%identity"
end

module Constants : sig @@ portable
  val zero : t
  val one : t
  val min_value : t
  val max_value : t
  val num_bits : t
end

module May_overflow_past_max_int : sig @@ portable
  external add : t -> t -> t = "%int16#_add"
  external succ : t -> t = "%int16#_succ"
  external mul : t -> t -> t = "%int16#_mul"
end

module May_overflow_past_min_int : sig @@ portable
  external pred : t -> t = "%int16#_pred"
  external sub : t -> t -> t = "%int16#_sub"
end

module Never_overflows : sig @@ portable
  external div : t -> t -> t = "%int16#_unsigned_div"
  external rem : t -> t -> t = "%int16#_unsigned_mod"
  external unsafe_div : t -> t -> t = "%int16#_unsafe_unsigned_div"
  external unsafe_rem : t -> t -> t = "%int16#_unsafe_unsigned_mod"
  external globalize : t @ local -> t = "%identity"
  external equal : t -> t -> bool = "%int16#_equal"
  external equal__local : t @ local -> t @ local -> bool = "%int16#_equal"
  external compare : t -> t -> int = "%int16#_unsigned_compare"
  external compare__local : t @ local -> t @ local -> int = "%int16#_unsigned_compare"
  external bit_and : t -> t -> t = "%int16#_and"
  external bit_or : t -> t -> t = "%int16#_or"
  external bit_xor : t -> t -> t = "%int16#_xor"
  external bswap : t -> t = "%int16#_bswap"

  external select : bool -> t -> t -> t = "caml_csel_value" "caml_csel_int16_untagged"
  [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

  val popcount : t -> t
  val clz : t -> t
  val ctz : t -> t
  val shift_left : t -> t -> t
  val shift_right : t -> t -> t
end

module O : sig @@ portable
  module May_overflow_past_max_int : sig @@ portable
    external ( + ) : t -> t -> t = "%int16#_add"
    external ( * ) : t -> t -> t = "%int16#_mul"
  end

  module May_overflow_past_min_int : sig @@ portable
    external ( - ) : t -> t -> t = "%int16#_sub"
  end

  module Never_overflows : sig @@ portable
    external ( / ) : t -> t -> t = "%int16#_unsigned_div"
    external rem : t -> t -> t = "%int16#_unsigned_mod"
    external ( = ) : t -> t -> bool = "%int16#_equal"
    external ( <> ) : t -> t -> bool = "%int16#_notequal"
    external ( >= ) : t -> t -> bool = "%int16#_unsigned_greaterequal"
    external ( > ) : t -> t -> bool = "%int16#_unsigned_greaterthan"
    external ( <= ) : t -> t -> bool = "%int16#_unsigned_lessequal"
    external ( < ) : t -> t -> bool = "%int16#_unsigned_lessthan"
    external ( land ) : t -> t -> t = "%int16#_and"
    external ( lor ) : t -> t -> t = "%int16#_or"
    external ( lxor ) : t -> t -> t = "%int16#_xor"
    val ( lsl ) : t -> t -> t
    val ( lsr ) : t -> t -> t
  end
end

include module type of struct
  include Constants
  include Conversions
  include May_overflow_past_max_int
  include May_overflow_past_min_int
  include Never_overflows
end
(*$*)
