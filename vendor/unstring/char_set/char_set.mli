@@ portable

open! Base

(** A [Char_set.t] is a fast, compact representation of a set of [Char.t]s; equivalent to
    a [char -> bool] or a [Set.M(Char).t].

    Comparison treats the membership bitset as an unsigned 256-bit integer, with character
    255 as the most significant bit.

    Ranges are taken to be inclusive on both sides, as is customary for character sets. *)

type t : immutable_data [@@deriving sexp_of, compare ~localize]

(** {2 Creators} *)

val empty : t
val all : t
val create : (char -> bool) -> t

(** Ranges [l, r] where [l > r] are ignored. *)
val of_ranges : (char * char) list -> t

(** {2 Operations} *)

val complement : t -> t
val intersection : t list -> t
val union : t list -> t

(** {2 Accessors} *)

val mem : t @ local -> char -> bool
val length : t -> int

(** Ranges are returned in their canonical form (grouped, sorted). *)
val to_ranges : t -> (char * char) list
