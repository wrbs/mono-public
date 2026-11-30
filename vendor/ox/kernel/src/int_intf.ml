exception Overflow

module Unsigned = struct
  [%%template
  [@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

  module type Constants = sig
    type t : k mod everything

    val zero : t
    val one : t
    val min_value : t
    val max_value : t
    val num_bits : t
  end

  module type Operations = sig @@ portable
    type t : k mod everything [@@deriving compare ~localize, equal ~localize, globalize]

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

    (** Returns the number of leading zeros in the binary representation of the input, as
        an integer between 0 and [num_bits], inclusive. *)
    val clz : t -> t

    (** Returns the number of trailing zeros in the binary representation of the input, as
        an integer between 0 and [num_bits], inclusive. *)
    val ctz : t -> t
  end

  (** Subset of [Operations] that never overflows. Always exposed at the top-level of int
      modules *)
  module type Never_overflows = sig @@ portable
    type t : k mod everything [@@deriving compare ~localize, equal ~localize, globalize]

    val div : t -> t -> t
    val rem : t -> t -> t
    val shift_left : t -> t -> t
    val shift_right : t -> t -> t
    val bit_and : t -> t -> t
    val bit_or : t -> t -> t
    val bit_xor : t -> t -> t
    val bswap : t -> t
    val select : bool -> t -> t -> t
    val popcount : t -> t
    val clz : t -> t
    val ctz : t -> t
  end

  module type O = sig @@ portable
    type t : k mod everything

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

  module type Operations_and_constants_and_o = sig
    type t : k mod everything

    include Operations [@kind k] with type t := t
    include Constants [@kind k] with type t := t
    module O : O [@kind k] with type t := t
  end

  module type S = sig
    type t : k mod everything
    [@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

    include Constants [@kind k] with type t := t
    include Never_overflows [@kind k] with type t := t

    module Wrapping : sig
      type nonrec t = t

      include Operations_and_constants_and_o [@kind k] with type t := t

      (** {2 Unsafe division}

          Unsafe versions of [div] and [rem]. Division by zero has architecture-dependent
          behavior. On X86, SIGFPE is raised. On Arm, 0 is returned and the program
          resumes normally. *)

      val unsafe_div : t -> t -> t
      val unsafe_rem : t -> t -> t
    end

    module Checked : Operations_and_constants_and_o [@kind k] with type t = t
  end]
end

module Signed = struct
  [%%template
  [@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

  module type Constants = sig
    type t : k mod everything

    val zero : t
    val one : t
    val min_value : t
    val max_value : t
    val num_bits : t
    val minus_one : t
  end

  module type Operations = sig @@ portable
    type t : k mod everything [@@deriving compare ~localize, equal ~localize, globalize]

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

    (** Returns the number of leading zeros in the binary representation of the input, as
        an integer between 0 and [num_bits], inclusive. *)
    val clz : t -> t

    (** Returns the number of trailing zeros in the binary representation of the input, as
        an integer between 0 and [num_bits], inclusive. *)
    val ctz : t -> t
  end

  (** Subset of [Operations] that never overflows. Always exposed at the top-level of int
      modules *)
  module type Never_overflows = sig @@ portable
    type t : k mod everything [@@deriving compare ~localize, equal ~localize, globalize]

    (* Signed division overflows since min_int / -1 = max_value + 1 *)
    val rem : t -> t -> t
    val shift_left : t -> t -> t
    val shift_right_arithmetic : t -> t -> t
    val shift_right_logical : t -> t -> t
    val bit_and : t -> t -> t
    val bit_or : t -> t -> t
    val bit_xor : t -> t -> t
    val bswap : t -> t
    val select : bool -> t -> t -> t
    val popcount : t -> t
    val clz : t -> t
    val ctz : t -> t
  end

  module type O = sig @@ portable
    type t : k mod everything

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

  module type Operations_and_constants_and_o = sig
    type t : k mod everything

    include Operations [@kind k] with type t := t
    include Constants [@kind k] with type t := t
    module O : O [@kind k] with type t := t
  end

  module type S = sig
    type t : k mod everything
    [@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

    include Constants [@kind k] with type t := t
    include Never_overflows [@kind k] with type t := t

    module Wrapping : sig
      type nonrec t = t

      include Operations_and_constants_and_o [@kind k] with type t := t

      (** {2 Unsafe division}

          Unsafe versions of [div] and [rem]. Division by zero has architecture-dependent
          behavior. On X86, SIGFPE is raised. On Arm, 0 is returned and the program
          resumes normally. Additionally, overflow on X86 (i.e. [div/rem min_value (-1)])
          may raise SIGFPE. *)

      val unsafe_div : t -> t -> t
      val unsafe_rem : t -> t -> t
    end

    module Checked : Operations_and_constants_and_o [@kind k] with type t = t
  end]
end
