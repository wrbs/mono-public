@@ portable

open! Base
open Numeric_types

include module type of struct
  include Float32_u
end @@ nonportable

external to_f64 : t -> f64 = "%float#_of_float32#"
external of_f64 : f64 -> t = "%float32#_of_float#"
val to_i64 : t -> i64 [@@zero_alloc]
external of_i64 : i64 -> t = "%float32#_of_int64#"

(** Alias old-style names *)

val to_float : [ `prefer_to_f64 ]
val of_float : [ `prefer_of_f64 ]
val to_float_u : [ `prefer_to_f64 ]
val of_float_u : [ `prefer_of_f64 ]
val to_int64 : [ `prefer_to_i64 ]
val of_int64 : [ `prefer_of_i64 ]
val to_int64_u : [ `prefer_to_i64 ]
val of_int64_u : [ `prefer_of_i64 ]
val to_float32 : [ `prefer_box ]
val of_float32 : [ `prefer_unbox ]
