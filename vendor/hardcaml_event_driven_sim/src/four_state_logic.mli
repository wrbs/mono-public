(** Four valued logic. (1, 0, X, Z) *)

open! Core
include Logic.S

val ( = ) : t -> t -> bool

(** All bits X. This is the initial value of a signal created by [create_signal] unless
    one is given explicitly. *)
val don't_care : int -> t

val high_impedance : int -> t
val resolve2 : t -> t -> t

(** [is_true t] is the value of [t] used as the condition of an [if] - the reset, clear
    and enable levels of a register, and the enable of a memory port. [t] must be one bit
    wide.

    This follows the default (non x-pessimistic) behaviour of Verilog and VHDL simulators:
    an X or Z condition is not true, so the guarded branch simply does not fire. No X is
    injected into the result. *)
val is_true : t -> bool

(** [is_false] is [is_true] with the polarity reversed: an X or Z value is neither true
    nor false. *)
val is_false : t -> bool

(** [is_rising_edge ~last t] is true when a one bit signal that was [last] and is now [t]
    has just had a rising edge, in the VHDL [rising_edge] sense: the transition must be
    from a pure 0 to a pure 1. If either side is X or Z there is no edge, so an undefined
    clock never ticks a register. *)
val is_rising_edge : last:t -> t -> bool

(** [is_falling_edge] is [is_rising_edge] with the polarity reversed: a pure 1 to pure 0
    transition. *)
val is_falling_edge : last:t -> t -> bool

(** Convert to two-state bits, returning all zeroes if any bit is X or Z *)
val to_bits_or_zero : t -> Hardcaml.Bits.t
