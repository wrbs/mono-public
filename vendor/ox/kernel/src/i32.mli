@@ portable

open! Base
open Numeric_types

(** @inline *)
include module type of struct
  include Int32_u
end

[%%rederive:
  type nonrec t = t
  [@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify]]

(** [int] conversions *)

external to_int_trunc : t -> int = "%int_of_int32#"
val to_int_exn : t -> int [@@zero_alloc]
external of_int_trunc : int -> t = "%int32#_of_int"
val of_int_exn : int -> t [@@zero_alloc]

(** [i64] conversions *)

external of_i64_trunc : i64 -> t = "%int32#_of_int64#"
val of_i64_exn : i64 -> t [@@zero_alloc]
external to_i64 : t -> i64 = "%int64#_of_int32#"

(** Alias old-style names *)

val to_int64_u : [ `prefer_to_i64 ]
val of_int64_u_trunc : [ `prefer_of_i64_trunc ]
val of_int64_u_exn : [ `prefer_of_i64_exn ]
val to_int64 : [ `prefer_to_i64 ]
val of_int64_trunc : [ `prefer_of_i64_trunc ]
val of_int64_exn : [ `prefer_of_i64_exn ]

(** [f64] conversions *)

val of_f64 : f64 -> t [@@zero_alloc]
external to_f64 : t -> f64 = "%float#_of_int32#"
external of_f64_unchecked : f64 -> t = "%int32#_of_float#"
val bits_of_f64 : f64 -> t [@@zero_alloc]
val f64_of_bits : t -> f64 [@@zero_alloc]

(** Alias old-style names *)

val to_float : [ `prefer_to_f64 ]
val of_float : [ `prefer_of_f64 ]
val of_float_unchecked : [ `prefer_of_f64_unchecked ]
val bits_of_float : [ `prefer_bits_of_f64 ]
val float_of_bits : [ `prefer_f64_of_bits ]

(** [isize] conversions *)

val of_isize_exn : isize -> t [@@zero_alloc]
val to_isize_exn : t -> isize [@@zero_alloc]
external of_isize_trunc : isize -> t = "%int32#_of_nativeint#"
external to_isize : t -> isize = "%nativeint#_of_int32#"

(** Alias old-style names *)

val of_nativeint_exn : [ `prefer_of_isize_exn ]
val to_nativeint_exn : [ `prefer_to_isize_exn ]
val of_nativeint_trunc : [ `prefer_of_isize_trunc ]
val to_nativeint : [ `prefer_to_isize ]

(** [int32] conversions *)

(** Alias old-style names *)

val of_int32_exn : [ `prefer_unbox ]
val to_int32_exn : [ `prefer_box ]
val to_int32 : [ `prefer_box ]
val of_int32 : [ `prefer_unbox ]

(** Constants *)

val zero : t
val one : t
val minus_one : t
val min_value : t
val max_value : t
val num_bits : t
