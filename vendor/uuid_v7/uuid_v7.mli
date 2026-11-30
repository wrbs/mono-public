@@ portable

open! Core
open! Async_kernel

(** {v
   Implementation of UUID V7 as specified in rfc9562, see
   https://datatracker.ietf.org/doc/rfc9562/ for more details.

   This library implements the extension where the nanosecond precision provided by
   [Time_ns.t] is used to populate the [rand_a] section of the UUID (see the appendix for
   the bit layout).

   Concretely this means that these UUID V7s should still be temporally sortable if
   they're generated with at least 245ns passing between generations.

   Why 245 ns?
   -----------
   245 ns = `1_000_000 / 2**12` = 1m nanos/ms / 12 bits reserved for `rand_a`
    v} *)

type t : mutable_data
[@@deriving compare ~localize, equal ~localize, hash, quickcheck, sexp]

include Comparator.S [@modality portable] with type t := t
include Comparable.S [@modality portable] with type t := t
include Hashable.S with type t := t

val create
  :  ?time_source:Time_source.t (** default = [Time_source.wall_clock ()] *)
  -> ?random_state:Random.State.t (** default = [Random.State.default] *)
  -> unit
  -> t
  @@ nonportable

(** Generates a V7 UUID string (e.g. [018f7798-02d0-7000-a58e-930ffced61e8]) *)
val to_string : t -> string

val of_string : string -> t

(** Like [to_string] but returns a [Uuid.t] directly. *)
val to_uuid : t -> Uuid.t

(** Like [to_string] but creates a UUID string without dashes (e.g.
    [018f779802d07000a58e930ffced61e8]) *)
val to_string_without_dashes : t -> string

(** Like [of_string] but parses UUID strings without dashes. *)
val of_string_without_dashes : string -> t

(** Like [to_string] but returns a Base58 encoded string (e.g. [CBCaGiyNr9xbcWqThC6Kh])

    This format is much more compact than regular hex encoding. Consider using this
    encoding if you don't need to maintain backwards compatibility with the UUID standard,
    nor the lexical ordering.

    NOTE: This format DOES NOT preserve the lexical ordering properties of UUIDv7. *)
val to_string_base58_encoded : t -> string

(** Parses a Base58 encoded string created by [to_string_base58_encoded] *)
val of_string_base58_encoded : string -> t

(** Like [to_string] but returns a Base32 encoded string (e.g.
    [2222222223S2323ZKXANNHLGU6])

    This format is much more compact than regular hex encoding. Consider using this
    encoding if you don't need to maintain backwards compatibility with the UUID standard.

    NOTE: This format DOES preserve the lexical ordering properties of UUIDv7. *)
val to_string_base32_encoded : t -> string

(** Parses a Base32 encoded string created by [to_string_base32_encoded] *)
val of_string_base32_encoded : string -> t

module With_base32_encoding : sig
  (** The [sexp] and [string] functions in this module produce Base32 encoded versions of
      the UUID. *)

  type nonrec t = t
  [@@deriving compare ~localize, equal ~localize, quickcheck, sexp, string]

  include Comparator.S with type t := t and type comparator_witness := comparator_witness
end

module Stable : sig
  module V1 : sig
    (** The [bin_io] functions below encode the UUID as raw bytes. The [sexp] and [string]
        functions produce dashed UUIDs. *)

    type nonrec t = t
    [@@deriving
      bin_io ~localize
      , stable_witness
      , compare ~localize
      , equal ~localize
      , hash
      , sexp
      , sexp_grammar
      , string]

    type nonrec comparator_witness = comparator_witness

    include
      Comparator.Stable.V1.S
      with type t := t
      with type comparator_witness := comparator_witness
  end

  module With_base32_encoding : sig
    module V1 : sig
      (** The [sexp] and [string] functions in this module produce Base32 encoded versions
          of the UUID. *)

      type nonrec t = t
      [@@deriving
        bin_io ~localize
        , stable_witness
        , compare ~localize
        , equal ~localize
        , hash
        , sexp
        , sexp_grammar
        , string]

      type nonrec comparator_witness = comparator_witness

      include
        Comparator.Stable.V1.S
        with type t := t
        with type comparator_witness := comparator_witness
    end
  end
end

module Private : sig
  val print_as_binary : t -> unit
  val as_bigstring : t -> Bigstring.t
end
