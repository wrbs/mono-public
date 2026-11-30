@@ portable

open! Base
open Numeric_types

(** An unsigned 64-bit integer with checked arithmetic. *)
type t = u64
[@@deriving compare ~localize, equal ~localize, globalize, sexp_of, quickcheck]

(** [int] conversions *)

(* [to_int_exn x] raises if [x] is not in [[0, Int.max_value]]. *)
val to_int_exn : t -> int [@@zero_alloc]

(* [of_int_exn x] raises if [x < 0]. *)
val of_int_exn : int -> t [@@zero_alloc]

(** [i64] conversions *)

(** [to_i64_wrapping x] converts [x] directly into an [i64] with wrap around: i.e., if
    [x > 2^63-1], then the [i64] result is negative. *)
external to_i64_wrapping : t -> i64 = "%identity"

(** [of_i64_wrapping x] converts [x] to a [w64] with wrap-around: i.e., if [x < 0], then
    the [w64] result overflows to a value that is [> 2^63 - 1]. *)
external of_i64_wrapping : i64 -> t = "%identity"

(** Constants *)

val zero : t
val one : t
val min_value : t
val max_value : t
val num_bits : t
