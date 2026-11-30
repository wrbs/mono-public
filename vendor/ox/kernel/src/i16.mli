@@ portable

open! Base
open Numeric_types

(** Signed 16-bit integers. *)

type t = i16
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

(** [int] conversions *)

external of_int_trunc : int -> t = "%int16#_of_int"
val of_int_exn : int -> t [@@zero_alloc]
external to_int : t -> int = "%int_of_int16#"

(** [i64] conversions *)

external of_i64_trunc : i64 -> t = "%int16#_of_int64#"
val of_i64_exn : i64 -> t [@@zero_alloc]
external to_i64 : t -> i64 = "%int64#_of_int16#"

(** Constants *)

val zero : t
val one : t
val minus_one : t
val min_value : t
val max_value : t
val num_bits : t

(** Operations that never overflow *)

(** Remainder corresponding to [div]. [rem a b] is negative or zero if [a < 0] and raises
    [Division_by_zero] if [b = 0]. *)
val rem : t -> t -> t

(** Unsafe version of [rem]. Division by zero has architecture-dependent behavior. On X86,
    SIGFPE is raised. On Arm, 0 is returned and the program resumes normally.
    Additionally, overflow on X86 (i.e. [div/rem min_value (-1)]) may raise SIGFPE. *)
val unsafe_rem : t -> t -> t

val box : t -> int16
val unbox : int16 -> t

(** {2 Bit-wise shifts}

    The second argument is the shift amount [b]. If [b] is not in the range
    [0 <= b < num_bits], it is wrapped into that range before performing the shift. *)

(** Shifts left, filling in with zeroes. *)
val shift_left : t -> t -> t

(** Shifts right, filling in with the leftmost bit of the input. This preserves the
    input's sign. *)
val shift_right_arithmetic : t -> t -> t

(** Shifts right, filling in with zeroes. *)
val shift_right_logical : t -> t -> t

val bit_and : t -> t -> t
val bit_or : t -> t -> t
val bit_xor : t -> t -> t

(** Reverses the order of the bytes. Useful for converting between big and little endian. *)
val bswap : t -> t

(** [select true a b = a] and [select false a b = b] *)
val select : bool -> t -> t -> t

(** Returns the number of 1 bits in the binary representation of the input. *)
val popcount : t -> t

(** Returns the number of leading zeros in the binary representation of the input, as an
    integer between 0 and [num_bits], inclusive. *)
val clz : t -> t

(** Returns the number of trailing zeros in the binary representation of the input, as an
    integer between 0 and [num_bits], inclusive. *)
val ctz : t -> t

module O : sig
  (** Operations that never overflow *)

  val ( = ) : t -> t -> bool
  val ( <> ) : t -> t -> bool
  val ( >= ) : t -> t -> bool
  val ( > ) : t -> t -> bool
  val ( <= ) : t -> t -> bool
  val ( < ) : t -> t -> bool
  val ( land ) : t -> t -> t
  val ( lor ) : t -> t -> t
  val ( lxor ) : t -> t -> t

  (** Operator form of [shift_left] *)
  val ( lsl ) : t -> t -> t

  (** Operator form of [shift_right_logical] *)
  val ( lsr ) : t -> t -> t

  (** Operator form of [shift_right_arithmetic] *)
  val ( asr ) : t -> t -> t
end

module Wrapping : sig
  type nonrec t = t [@@deriving compare ~localize, equal ~localize, globalize]

  val zero : t
  val one : t
  val min_value : t
  val max_value : t
  val num_bits : t
  val minus_one : t
  val add : t -> t -> t
  val sub : t -> t -> t
  val neg : t -> t
  val succ : t -> t
  val pred : t -> t
  val mul : t -> t -> t

  (** Integer division. The result is rounded towards zero. [div a b] raises
      [Division_by_zero] if [b = 0]. *)
  val div : t -> t -> t

  (** Remainder corresponding to [div]. [rem a b] is negative or zero if [a < 0] and
      raises [Division_by_zero] if [b = 0]. *)
  val rem : t -> t -> t

  (** {2 Bit-wise shifts}

      The second argument is the shift amount [b]. If [b] is not in the range
      [0 <= b < num_bits], it is wrapped into that range before performing the shift. *)

  (** Shifts left, filling in with zeroes. *)
  val shift_left : t -> t -> t

  (** Shifts right, filling in with the leftmost bit of the input. This preserves the
      input's sign. *)
  val shift_right_arithmetic : t -> t -> t

  (** Shifts right, filling in with zeroes. *)
  val shift_right_logical : t -> t -> t

  val bit_and : t -> t -> t
  val bit_or : t -> t -> t
  val bit_xor : t -> t -> t

  (** Reverses the order of the bytes. Useful for converting between big and little
      endian. *)
  val bswap : t -> t

  (** [select true a b = a] and [select false a b = b] *)
  val select : bool -> t -> t -> t

  (** Returns the number of 1 bits in the binary representation of the input. *)
  val popcount : t -> t

  (** Returns the number of leading zeros in the binary representation of the input, as an
      integer between 0 and [num_bits], inclusive. *)
  val clz : t -> t

  (** Returns the number of trailing zeros in the binary representation of the input, as
      an integer between 0 and [num_bits], inclusive. *)
  val ctz : t -> t

  module O : sig
    val ( + ) : t -> t -> t
    val ( - ) : t -> t -> t
    val ( * ) : t -> t -> t
    val ( ~- ) : t -> t

    (** Operator form of [div] *)
    val ( / ) : t -> t -> t

    val rem : t -> t -> t
    val ( = ) : t -> t -> bool
    val ( <> ) : t -> t -> bool
    val ( >= ) : t -> t -> bool
    val ( > ) : t -> t -> bool
    val ( <= ) : t -> t -> bool
    val ( < ) : t -> t -> bool

    (** Operator form of [shift_left] *)
    val ( lsl ) : t -> t -> t

    (** Operator form of [shift_right_logical] *)
    val ( lsr ) : t -> t -> t

    (** Operator form of [shift_right_arithmetic] *)
    val ( asr ) : t -> t -> t

    val ( land ) : t -> t -> t
    val ( lor ) : t -> t -> t
    val ( lxor ) : t -> t -> t
  end

  (** {2 Unsafe division}

      Unsafe versions of [div] and [rem]. Division by zero has architecture-dependent
      behavior. On X86, SIGFPE is raised. On Arm, 0 is returned and the program resumes
      normally. Additionally, overflow on X86 (i.e. [div/rem min_value (-1)]) may raise
      SIGFPE. *)

  val unsafe_div : t -> t -> t
  val unsafe_rem : t -> t -> t
end

module Checked : sig
  type nonrec t = t [@@deriving compare ~localize, equal ~localize, globalize]

  val zero : t
  val one : t
  val min_value : t
  val max_value : t
  val num_bits : t
  val minus_one : t
  val add : t -> t -> t
  val sub : t -> t -> t
  val neg : t -> t
  val succ : t -> t
  val pred : t -> t
  val mul : t -> t -> t

  (** Integer division. The result is rounded towards zero. [div a b] raises
      [Division_by_zero] if [b = 0]. *)
  val div : t -> t -> t

  (** Remainder corresponding to [div]. [rem a b] is negative or zero if [a < 0] and
      raises [Division_by_zero] if [b = 0]. *)
  val rem : t -> t -> t

  (** {2 Bit-wise shifts}

      The second argument is the shift amount [b]. If [b] is not in the range
      [0 <= b < num_bits], it is wrapped into that range before performing the shift. *)

  (** Shifts left, filling in with zeroes. *)
  val shift_left : t -> t -> t

  (** Shifts right, filling in with the leftmost bit of the input. This preserves the
      input's sign. *)
  val shift_right_arithmetic : t -> t -> t

  (** Shifts right, filling in with zeroes. *)
  val shift_right_logical : t -> t -> t

  val bit_and : t -> t -> t
  val bit_or : t -> t -> t
  val bit_xor : t -> t -> t

  (** Reverses the order of the bytes. Useful for converting between big and little
      endian. *)
  val bswap : t -> t

  (** [select true a b = a] and [select false a b = b] *)
  val select : bool -> t -> t -> t

  (** Returns the number of 1 bits in the binary representation of the input. *)
  val popcount : t -> t

  (** Returns the number of leading zeros in the binary representation of the input, as an
      integer between 0 and [num_bits], inclusive. *)
  val clz : t -> t

  (** Returns the number of trailing zeros in the binary representation of the input, as
      an integer between 0 and [num_bits], inclusive. *)
  val ctz : t -> t

  module O : sig
    val ( + ) : t -> t -> t
    val ( - ) : t -> t -> t
    val ( * ) : t -> t -> t
    val ( ~- ) : t -> t

    (** Operator form of [div] *)
    val ( / ) : t -> t -> t

    val rem : t -> t -> t
    val ( = ) : t -> t -> bool
    val ( <> ) : t -> t -> bool
    val ( >= ) : t -> t -> bool
    val ( > ) : t -> t -> bool
    val ( <= ) : t -> t -> bool
    val ( < ) : t -> t -> bool

    (** Operator form of [shift_left] *)
    val ( lsl ) : t -> t -> t

    (** Operator form of [shift_right_logical] *)
    val ( lsr ) : t -> t -> t

    (** Operator form of [shift_right_arithmetic] *)
    val ( asr ) : t -> t -> t

    val ( land ) : t -> t -> t
    val ( lor ) : t -> t -> t
    val ( lxor ) : t -> t -> t
  end
end

module For_testing : sig
  include module type of struct
    include I16_0.Conversions
  end
end

(** [f64] conversions *)

val of_f64 : f64 -> t [@@zero_alloc]
external to_f64 : t -> f64 = "%float#_of_int16#"

(** Alias old-style names *)

val of_int : [ `prefer_of_int_trunc ]
val of_float : [ `prefer_of_f64 ]
val to_float : [ `prefer_to_f64 ]
val of_int16 : [ `prefer_unbox ]
val to_int16 : [ `prefer_box ]
