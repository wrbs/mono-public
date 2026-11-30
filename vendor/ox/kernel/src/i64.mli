@@ portable

open! Base
open Numeric_types

include module type of struct
  include Int64_u
end

(** [i32] conversions *)

external of_i32 : i32 -> t = "%int64#_of_int32#"
external to_i32_trunc : t -> i32 = "%int32#_of_int64#"
val to_i32_exn : t -> i32 [@@zero_alloc]

(** Alias old-style names *)

val of_int32 : [ `prefer_of_i32 ]
val of_int32_exn : [ `prefer_of_i32 ]
val to_int32 : [ `prefer_to_i32_exn ]
val to_int32_exn : [ `prefer_to_i32_exn ]
val to_int32_trunc : [ `prefer_to_i32_trunc ]

(** [isize] conversions *)

val to_isize_exn : t -> isize [@@zero_alloc]
external of_isize : isize -> t = "%int64#_of_nativeint#"
external to_isize_trunc : t -> isize = "%nativeint#_of_int64#"

(** Alias old-style names *)

val of_nativeint : [ `prefer_of_isize ]
val of_nativeint_exn : [ `prefer_of_isize ]
val to_nativeint : [ `prefer_to_isize_exn ]
val to_nativeint_exn : [ `prefer_to_isize_exn ]
val to_nativeint_trunc : [ `prefer_to_isize_trunc ]

(** [f64] conversions *)

val of_f64 : f64 -> t [@@zero_alloc]
external to_f64 : t -> f64 = "%float#_of_int64#"
external of_f64_unchecked : f64 -> t = "%int64#_of_float#"
val bits_of_f64 : f64 -> t [@@zero_alloc]
val f64_of_bits : t -> f64 [@@zero_alloc]

(** Alias old-style names *)

val to_float : [ `prefer_to_f64 ]
val of_float : [ `prefer_of_f64 ]
val of_float_unchecked : [ `prefer_of_f64_unchecked ]
val bits_of_float : [ `prefer_bits_of_f64 ]
val float_of_bits : [ `prefer_f64_of_bits ]

(** [int64] conversions *)

(** Alias old-style names *)

val to_int64 : [ `prefer_box ]
val of_int64 : [ `prefer_unbox ]
val of_int64_exn : [ `prefer_unbox ]

(** Constants *)

val zero : t
val one : t
val minus_one : t
val min_value : t
val max_value : t
val num_bits : t
