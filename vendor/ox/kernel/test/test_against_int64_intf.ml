open! Ox_kernel

(** Tests N-bit integer wrapping primitives by comparing to an emulation using [int64].
    Every operation is exercised by [Base_quickcheck] over randomly generated values and
    by every constant the module exposes.

    These tests are organized into functor/signature pairs that test a particular group of
    operations. For example, [Make_sign_agnostic (_ : Sign_agnostic)] tests operations
    that don't depend on signedness, like wrapping addition and equality. The shape of the
    signatures mirror those of the int modules to make the functors easier to call. *)

[%%template
[@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

module type Common = sig
  type t : k mod everything

  (* Used to create quickcheck generators for [int64]s emulating [t]s *)
  val to_i64 : t -> I64.t
  val of_i64_trunc : I64.t -> t
  val zero : t
  val one : t
  val min_value : t
  val max_value : t
  val num_bits : t
  val equal : t @ l -> t @ l -> bool [@@mode l = (global, local)]
end

module type Sign_agnostic = sig
  include Common [@kind k]

  val globalize : t @ local -> t
  val shift_left : t -> t -> t
  val bit_and : t -> t -> t
  val bit_or : t -> t -> t
  val bit_xor : t -> t -> t
  val bswap : t -> t
  val select : bool -> t -> t -> t
  val popcount : t -> t
  val clz : t -> t
  val ctz : t -> t

  module O : sig
    val ( = ) : t -> t -> bool
    val ( <> ) : t -> t -> bool
    val ( >= ) : t -> t -> bool
    val ( > ) : t -> t -> bool
    val ( <= ) : t -> t -> bool
    val ( < ) : t -> t -> bool
    val ( lsl ) : t -> t -> t
    val ( land ) : t -> t -> t
    val ( lor ) : t -> t -> t
    val ( lxor ) : t -> t -> t
  end

  module Wrapping : sig
    val add : t -> t -> t
    val succ : t -> t
    val mul : t -> t -> t
    val pred : t -> t
    val sub : t -> t -> t

    (* Only for checking they are equal to the [O] aliases *)
    val div : t -> t -> t
    val rem : t -> t -> t

    module O : sig
      val ( + ) : t -> t -> t
      val ( * ) : t -> t -> t
      val ( - ) : t -> t -> t
      val ( / ) : t -> t -> t
      val rem : t -> t -> t
    end
  end
end

module type Signed = sig
  include Common [@kind k]

  val minus_one : t
  val compare : t @ l -> t @ l -> int [@@mode l = (global, local)]
  val shift_right_logical : t -> t -> t
  val shift_right_arithmetic : t -> t -> t

  module O : sig
    val ( >= ) : t -> t -> bool
    val ( > ) : t -> t -> bool
    val ( <= ) : t -> t -> bool
    val ( < ) : t -> t -> bool
    val ( lsr ) : t -> t -> t
    val ( asr ) : t -> t -> t
  end

  module Wrapping : sig
    val div : t -> t -> t
    val rem : t -> t -> t
    val unsafe_div : t -> t -> t
    val unsafe_rem : t -> t -> t
    val neg : t -> t

    module O : sig
      val ( / ) : t -> t -> t
      val rem : t -> t -> t
      val ( ~- ) : t -> t
    end
  end
end

module type Unsigned = sig
  include Common [@kind k]

  val compare : t @ l -> t @ l -> int [@@mode l = (global, local)]
  val shift_right : t -> t -> t

  module O : sig
    val ( >= ) : t -> t -> bool
    val ( > ) : t -> t -> bool
    val ( <= ) : t -> t -> bool
    val ( < ) : t -> t -> bool
    val ( lsr ) : t -> t -> t
  end

  module Wrapping : sig
    val div : t -> t -> t
    val rem : t -> t -> t
    val unsafe_div : t -> t -> t
    val unsafe_rem : t -> t -> t

    module O : sig
      val ( / ) : t -> t -> t
      val rem : t -> t -> t
    end
  end
end

module type Conversions = sig
  include Common [@kind k]

  module For_testing : sig
    val of_int : int -> t
    val of_i8 : int8# -> t
    val of_i16 : int16# -> t
    val of_i32 : i32 -> t
    val of_i64 : i64 -> t
    val of_isize : isize -> t
    val of_f64 : float# -> t
    val of_f32 : f32 -> t
    val to_int : t -> int
    val to_i8 : t -> int8#
    val to_i16 : t -> int16#
    val to_i32 : t -> i32
    val to_i64 : t -> i64
    val to_isize : t -> isize
    val to_f64 : t -> float#
    val to_f32 : t -> f32
  end
end]

module type%template S = sig
  [@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

  module Test_sign_agnostic (M : Sign_agnostic [@kind k]) : sig end
  module Test_signed (M : Signed [@kind k]) : sig end
  module Test_unsigned (M : Unsigned [@kind k]) : sig end
  module Test_conversions (M : Conversions [@kind k]) : sig end
end
