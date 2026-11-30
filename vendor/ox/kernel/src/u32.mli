@@ portable

open! Base
open Numeric_types

(** An unsigned 32-bit integer with checked arithmetic. *)

type t = u32
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

(** [int] conversions *)

val of_int_trunc : int -> t [@@zero_alloc]
val of_int_exn : int -> t [@@zero_alloc]
val to_int_trunc : t -> int [@@zero_alloc]
val to_int_exn : t -> int [@@zero_alloc]

(** [i64] conversions *)

external of_i64_trunc : i64 -> t = "%int32#_of_int64#"
val of_i64_exn : i64 -> t [@@zero_alloc]
val to_i64 : t -> i64 [@@zero_alloc]

(** [i32] conversions *)

external of_i32_wrapping : I32.t -> t = "%identity"
external to_i32_wrapping : t -> I32.t = "%identity"

(** Constants *)

val zero : t
val one : t
val min_value : t
val max_value : t
val num_bits : t
