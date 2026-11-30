(*$ Ox_kernel_cinaps.Int.(generate0 usize_desc Sig) *)
open Numeric_types

type t = usize

module Conversions : sig @@ portable
  external of_isize : isize -> t = "%identity"
  external to_isize : t -> isize = "%identity"
end

module Constants : sig @@ portable
  val zero : t
  val one : t
  val min_value : t
  val max_value : t
  val num_bits : t
end

module May_overflow_past_max_int : sig @@ portable
  external add : t -> t -> t = "%nativeint#_add"
  external succ : t -> t = "%nativeint#_succ"
  external mul : t -> t -> t = "%nativeint#_mul"
end

module May_overflow_past_min_int : sig @@ portable
  external pred : t -> t = "%nativeint#_pred"
  external sub : t -> t -> t = "%nativeint#_sub"
end

module Never_overflows : sig @@ portable
  external div : t -> t -> t = "%nativeint#_unsigned_div"
  external rem : t -> t -> t = "%nativeint#_unsigned_mod"
  external unsafe_div : t -> t -> t = "%nativeint#_unsafe_unsigned_div"
  external unsafe_rem : t -> t -> t = "%nativeint#_unsafe_unsigned_mod"
  external globalize : t @ local -> t = "%identity"
  external equal : t -> t -> bool = "%nativeint#_equal"
  external equal__local : t @ local -> t @ local -> bool = "%nativeint#_equal"
  external compare : t -> t -> int = "%nativeint#_unsigned_compare"
  external compare__local : t @ local -> t @ local -> int = "%nativeint#_unsigned_compare"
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
  val shift_right : t -> t -> t
end

module O : sig @@ portable
  module May_overflow_past_max_int : sig @@ portable
    external ( + ) : t -> t -> t = "%nativeint#_add"
    external ( * ) : t -> t -> t = "%nativeint#_mul"
  end

  module May_overflow_past_min_int : sig @@ portable
    external ( - ) : t -> t -> t = "%nativeint#_sub"
  end

  module Never_overflows : sig @@ portable
    external ( / ) : t -> t -> t = "%nativeint#_unsigned_div"
    external rem : t -> t -> t = "%nativeint#_unsigned_mod"
    external ( = ) : t -> t -> bool = "%nativeint#_equal"
    external ( <> ) : t -> t -> bool = "%nativeint#_notequal"
    external ( >= ) : t -> t -> bool = "%nativeint#_unsigned_greaterequal"
    external ( > ) : t -> t -> bool = "%nativeint#_unsigned_greaterthan"
    external ( <= ) : t -> t -> bool = "%nativeint#_unsigned_lessequal"
    external ( < ) : t -> t -> bool = "%nativeint#_unsigned_lessthan"
    external ( land ) : t -> t -> t = "%nativeint#_and"
    external ( lor ) : t -> t -> t = "%nativeint#_or"
    external ( lxor ) : t -> t -> t = "%nativeint#_xor"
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
