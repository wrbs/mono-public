@@ portable

open! Base
open Numeric_types

include module type of struct
  include Float_u
end

module Option : sig
  include module type of struct
    include Option
  end

  val%template box : t -> Packed_float_option.t @ l
  [@@zero_alloc_if_stack a] [@@alloc a @ l = (heap_global, stack_local)]

  val unbox : Packed_float_option.t @ local -> t [@@zero_alloc]
end

external to_f32 : t -> f32 = "%float32#_of_float#"
external of_f32 : f32 -> t = "%float#_of_float32#"
val to_i64 : t -> i64 [@@zero_alloc]
external of_i64 : i64 -> t = "%float#_of_int64#"

(** Alias old-style names *)

val to_float32_u : [ `prefer_to_f32 ]
val of_float32_u : [ `prefer_of_f32 ]
val to_int64 : [ `prefer_to_i64 ]
val of_int64 : [ `prefer_of_i64 ]
val to_float : [ `prefer_box ]
val of_float : [ `prefer_unbox ]
