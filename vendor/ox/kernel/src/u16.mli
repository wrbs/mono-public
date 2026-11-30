@@ portable

open! Base
open Numeric_types

(** Unsigned 16-bit integers. *)

type t = u16
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

(** [int] conversions *)

external of_int_trunc : int -> t = "%int16#_of_int"
val of_int_exn : int -> t [@@zero_alloc]
val to_int : t -> int [@@zero_alloc]

(** [i64] conversions *)

external of_i64_trunc : i64 -> t = "%int16#_of_int64#"
val of_i64_exn : i64 -> t [@@zero_alloc]
val to_i64 : t -> i64 [@@zero_alloc]

(** [i16] conversions *)

external of_i16_wrapping : i16 -> t = "%identity"
external to_i16_wrapping : t -> i16 = "%identity"

(** Constants *)

val zero : t
val one : t
val min_value : t
val max_value : t
val num_bits : t

(** Operations that never overflow *)

(** Integer division. The result is rounded towards zero. [div a b] raises
    [Division_by_zero] if [b = 0]. *)
val div : t -> t -> t

(** Remainder corresponding to [div]. [rem a b] raises [Division_by_zero] if [b = 0]. *)
val rem : t -> t -> t

(** {2 Unsafe division}

    Unsafe versions of [div] and [rem]. Division by zero has architecture-dependent
    behavior. On X86, SIGFPE is raised. On Arm, 0 is returned and the program resumes
    normally. *)

val unsafe_div : t -> t -> t
val unsafe_rem : t -> t -> t

(** {2 Bit-wise shifts}

    The second argument is the shift amount [b]. If [b] is not in the range
    [b < num_bits], it is wrapped into that range before performing the shift. *)

(** Shifts left, filling in with zeroes. *)
val shift_left : t -> t -> t

(** Shifts right, filling in with zeroes. *)
val shift_right : t -> t -> t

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

  (** Operator form of [div] *)
  val ( / ) : t -> t -> t

  val rem : t -> t -> t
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

  (** Operator form of [shift_right] *)
  val ( lsr ) : t -> t -> t
end

module Wrapping : sig
  type nonrec t = t [@@deriving compare ~localize, equal ~localize, globalize]

  val zero : t
  val one : t
  val min_value : t
  val max_value : t
  val num_bits : t
  val add : t -> t -> t
  val sub : t -> t -> t
  val succ : t -> t
  val pred : t -> t
  val mul : t -> t -> t

  (** Integer division. The result is rounded towards zero. [div a b] raises
      [Division_by_zero] if [b = 0]. *)
  val div : t -> t -> t

  (** Remainder corresponding to [div]. [rem a b] raises [Division_by_zero] if [b = 0]. *)
  val rem : t -> t -> t

  (** {2 Bit-wise shifts}

      The second argument is the shift amount [b]. If [b] is not in the range
      [b < num_bits], it is wrapped into that range before performing the shift. *)

  (** Shifts left, filling in with zeroes. *)
  val shift_left : t -> t -> t

  (** Shifts right, filling in with zeroes. *)
  val shift_right : t -> t -> t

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

    (** Operator form of [shift_right] *)
    val ( lsr ) : t -> t -> t

    val ( land ) : t -> t -> t
    val ( lor ) : t -> t -> t
    val ( lxor ) : t -> t -> t
  end

  (** {2 Unsafe division}

      Unsafe versions of [div] and [rem]. Division by zero has architecture-dependent
      behavior. On X86, SIGFPE is raised. On Arm, 0 is returned and the program resumes
      normally. *)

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
  val add : t -> t -> t
  val sub : t -> t -> t
  val succ : t -> t
  val pred : t -> t
  val mul : t -> t -> t

  (** Integer division. The result is rounded towards zero. [div a b] raises
      [Division_by_zero] if [b = 0]. *)
  val div : t -> t -> t

  (** Remainder corresponding to [div]. [rem a b] raises [Division_by_zero] if [b = 0]. *)
  val rem : t -> t -> t

  (** {2 Bit-wise shifts}

      The second argument is the shift amount [b]. If [b] is not in the range
      [b < num_bits], it is wrapped into that range before performing the shift. *)

  (** Shifts left, filling in with zeroes. *)
  val shift_left : t -> t -> t

  (** Shifts right, filling in with zeroes. *)
  val shift_right : t -> t -> t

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

    (** Operator form of [shift_right] *)
    val ( lsr ) : t -> t -> t

    val ( land ) : t -> t -> t
    val ( lor ) : t -> t -> t
    val ( lxor ) : t -> t -> t
  end
end

module For_testing : sig
  include module type of struct
    include U16_0.Conversions
  end
end
