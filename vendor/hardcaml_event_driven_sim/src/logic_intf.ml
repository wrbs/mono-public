open! Core

module type S = sig
  include Hardcaml.Comb.S

  val to_bits_exn : t -> Hardcaml.Bits.t
  val to_bits_or_zero : t -> Hardcaml.Bits.t
  val of_bits : Hardcaml.Bits.t -> t
  val to_four_state_logic : t -> Hardcaml.Four_state_logic.t
  val compare : t -> t -> int

  (** True if no bit of [t] is X or Z. Always true for two-state logic. *)
  val is_pure : t -> bool

  (** All bits X, which is what an operation with an undefined result evaluates to (for
      example a memory read at an X address).

      Two-state logic has no way to represent an undefined value and returns zero. This is
      unreachable in practice: two-state values are always pure, so no two-state operation
      ever has an undefined result. *)
  val undefined : int -> t

  (** [is_true t] is the value of [t] used as the condition of an [if] - the reset, clear
      and enable levels of a register, and the enable of a memory port. [t] must be one
      bit wide.

      This follows the default (non x-pessimistic) behaviour of Verilog and VHDL
      simulators: an X or Z condition is not true, so the guarded branch simply does not
      fire. No X is injected into the result.

      For two-state logic this must be exactly [to_bool]. *)
  val is_true : t -> bool

  (** [is_false] is [is_true] with the polarity reversed: an X or Z value is neither true
      nor false.

      For two-state logic this must be exactly [not (to_bool t)]. *)
  val is_false : t -> bool

  (** [is_rising_edge ~last t] is true when a one bit signal that was [last] and is now
      [t] has just had a rising edge, in the VHDL [rising_edge] sense: the transition must
      be from a pure 0 to a pure 1. If either side is X or Z there is no edge, so an
      undefined clock never ticks a register.

      For two-state logic this must be exactly [to_bool t && not (to_bool last)]. *)
  val is_rising_edge : last:t -> t -> bool

  (** [is_falling_edge] is [is_rising_edge] with the polarity reversed: a pure 1 to pure 0
      transition.

      For two-state logic this must be exactly [(not (to_bool t)) && to_bool last]. *)
  val is_falling_edge : last:t -> t -> bool

  (** Convert from a VHDL-style 9-state bit string ([0 1 X Z U W L H -]). The alphabet is
      matched case insensitively, so that Verilog VPI backends which report lower case
      [x]/[z] behave the same as VHDL backends which report upper case.

      If [strict] (the default is [false]), only those bit values which map exactly to a
      bit value in the current logic scheme are allowed; anything else raises.

      When not [strict], [L] maps to [0] and [H] maps to [1] in all logic schemes, and for
      four-state logic [U], [W] and [-] map to [X]. Two-state logic has nothing sensible
      to map [X], [Z], [U], [W] or [-] to, so it raises on them even when not [strict]. *)
  val of_string_9_state : ?strict:bool -> string -> t

  (** Create a simulator signal. Without [initial_value] the signal starts at the default
      for this logic - zero for two-state logic, and all X for logics which can represent
      it. *)
  val create_signal
    :  ?initial_value:t
    -> ?resolution:[ `Unresolved | `Resolved ]
    -> int
    -> t Event_driven_sim.Simulator.Signal.t

  (** Whether this logic can only represent 0 and 1.

      It is used for RTL generation, where there are different types depending on
      two-state vs not-two-state *)
  val is_twostate : bool
end

module type Logic = sig
  module type S = S
end
