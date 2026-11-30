@@ portable

open! Base
module Bigarray = Stdlib.Bigarray
open Bigarray

(*$ Unboxed_indexing_cinaps.Bigarray.generate Intf *)
module Array1 : sig
  val unsafe_get_float32
    :  (float, float32_elt, c_layout) Bigarray.Array1.t
    -> int
    -> float32_u
  [@@zero_alloc]

  val get_float32 : (float, float32_elt, c_layout) Bigarray.Array1.t -> int -> float32_u
  [@@zero_alloc]

  val unsafe_set_float32
    :  (float, float32_elt, c_layout) Bigarray.Array1.t
    -> int
    -> float32_u
    -> unit
  [@@zero_alloc]

  val set_float32
    :  (float, float32_elt, c_layout) Bigarray.Array1.t
    -> int
    -> float32_u
    -> unit
  [@@zero_alloc]

  val unsafe_get_float64
    :  (float, float64_elt, c_layout) Bigarray.Array1.t
    -> int
    -> float#
  [@@zero_alloc]

  val get_float64 : (float, float64_elt, c_layout) Bigarray.Array1.t -> int -> float#
  [@@zero_alloc]

  val unsafe_set_float64
    :  (float, float64_elt, c_layout) Bigarray.Array1.t
    -> int
    -> float#
    -> unit
  [@@zero_alloc]

  val set_float64
    :  (float, float64_elt, c_layout) Bigarray.Array1.t
    -> int
    -> float#
    -> unit
  [@@zero_alloc]

  val unsafe_get_int32 : (int32, int32_elt, c_layout) Bigarray.Array1.t -> int -> int32_u
  [@@zero_alloc]

  val get_int32 : (int32, int32_elt, c_layout) Bigarray.Array1.t -> int -> int32_u
  [@@zero_alloc]

  val unsafe_set_int32
    :  (int32, int32_elt, c_layout) Bigarray.Array1.t
    -> int
    -> int32_u
    -> unit
  [@@zero_alloc]

  val set_int32 : (int32, int32_elt, c_layout) Bigarray.Array1.t -> int -> int32_u -> unit
  [@@zero_alloc]

  val unsafe_get_int64 : (int64, int64_elt, c_layout) Bigarray.Array1.t -> int -> int64_u
  [@@zero_alloc]

  val get_int64 : (int64, int64_elt, c_layout) Bigarray.Array1.t -> int -> int64_u
  [@@zero_alloc]

  val unsafe_set_int64
    :  (int64, int64_elt, c_layout) Bigarray.Array1.t
    -> int
    -> int64_u
    -> unit
  [@@zero_alloc]

  val set_int64 : (int64, int64_elt, c_layout) Bigarray.Array1.t -> int -> int64_u -> unit
  [@@zero_alloc]

  val unsafe_get_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
    -> int
    -> nativeint_u
  [@@zero_alloc]

  val get_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
    -> int
    -> nativeint_u
  [@@zero_alloc]

  val unsafe_set_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
    -> int
    -> nativeint_u
    -> unit
  [@@zero_alloc]

  val set_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
    -> int
    -> nativeint_u
    -> unit
  [@@zero_alloc]
end

module Array2 : sig
  val unsafe_get_float32
    :  (float, float32_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> float32_u
  [@@zero_alloc]

  val get_float32
    :  (float, float32_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> float32_u
  [@@zero_alloc]

  val unsafe_set_float32
    :  (float, float32_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> float32_u
    -> unit
  [@@zero_alloc]

  val set_float32
    :  (float, float32_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> float32_u
    -> unit
  [@@zero_alloc]

  val unsafe_get_float64
    :  (float, float64_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> float#
  [@@zero_alloc]

  val get_float64
    :  (float, float64_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> float#
  [@@zero_alloc]

  val unsafe_set_float64
    :  (float, float64_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> float#
    -> unit
  [@@zero_alloc]

  val set_float64
    :  (float, float64_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> float#
    -> unit
  [@@zero_alloc]

  val unsafe_get_int32
    :  (int32, int32_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> int32_u
  [@@zero_alloc]

  val get_int32 : (int32, int32_elt, c_layout) Bigarray.Array2.t -> int -> int -> int32_u
  [@@zero_alloc]

  val unsafe_set_int32
    :  (int32, int32_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> int32_u
    -> unit
  [@@zero_alloc]

  val set_int32
    :  (int32, int32_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> int32_u
    -> unit
  [@@zero_alloc]

  val unsafe_get_int64
    :  (int64, int64_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> int64_u
  [@@zero_alloc]

  val get_int64 : (int64, int64_elt, c_layout) Bigarray.Array2.t -> int -> int -> int64_u
  [@@zero_alloc]

  val unsafe_set_int64
    :  (int64, int64_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> int64_u
    -> unit
  [@@zero_alloc]

  val set_int64
    :  (int64, int64_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> int64_u
    -> unit
  [@@zero_alloc]

  val unsafe_get_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> nativeint_u
  [@@zero_alloc]

  val get_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> nativeint_u
  [@@zero_alloc]

  val unsafe_set_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> nativeint_u
    -> unit
  [@@zero_alloc]

  val set_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
    -> int
    -> int
    -> nativeint_u
    -> unit
  [@@zero_alloc]
end

module Array3 : sig
  val unsafe_get_float32
    :  (float, float32_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> float32_u
  [@@zero_alloc]

  val get_float32
    :  (float, float32_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> float32_u
  [@@zero_alloc]

  val unsafe_set_float32
    :  (float, float32_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> float32_u
    -> unit
  [@@zero_alloc]

  val set_float32
    :  (float, float32_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> float32_u
    -> unit
  [@@zero_alloc]

  val unsafe_get_float64
    :  (float, float64_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> float#
  [@@zero_alloc]

  val get_float64
    :  (float, float64_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> float#
  [@@zero_alloc]

  val unsafe_set_float64
    :  (float, float64_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> float#
    -> unit
  [@@zero_alloc]

  val set_float64
    :  (float, float64_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> float#
    -> unit
  [@@zero_alloc]

  val unsafe_get_int32
    :  (int32, int32_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> int32_u
  [@@zero_alloc]

  val get_int32
    :  (int32, int32_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> int32_u
  [@@zero_alloc]

  val unsafe_set_int32
    :  (int32, int32_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> int32_u
    -> unit
  [@@zero_alloc]

  val set_int32
    :  (int32, int32_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> int32_u
    -> unit
  [@@zero_alloc]

  val unsafe_get_int64
    :  (int64, int64_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> int64_u
  [@@zero_alloc]

  val get_int64
    :  (int64, int64_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> int64_u
  [@@zero_alloc]

  val unsafe_set_int64
    :  (int64, int64_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> int64_u
    -> unit
  [@@zero_alloc]

  val set_int64
    :  (int64, int64_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> int64_u
    -> unit
  [@@zero_alloc]

  val unsafe_get_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> nativeint_u
  [@@zero_alloc]

  val get_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> nativeint_u
  [@@zero_alloc]

  val unsafe_set_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> nativeint_u
    -> unit
  [@@zero_alloc]

  val set_nativeint
    :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
    -> int
    -> int
    -> int
    -> nativeint_u
    -> unit
  [@@zero_alloc]
end

module Indexed_by_int8 : sig
  module Array1 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float

    val get_float16 : (float, float16_elt, c_layout) Bigarray.Array1.t -> int8# -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float#
    [@@zero_alloc]

    val get_float64 : (float, float64_elt, c_layout) Bigarray.Array1.t -> int8# -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int32_u
    [@@zero_alloc]

    val get_int32 : (int32, int32_elt, c_layout) Bigarray.Array1.t -> int8# -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int64_u
    [@@zero_alloc]

    val get_int64 : (int64, int64_elt, c_layout) Bigarray.Array1.t -> int8# -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int8# -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int8# -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int8# -> int -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> char
    [@@zero_alloc]

    val get_char : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t -> int8# -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int8#
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array2 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array2.t -> int8# -> int8# -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int8#
      -> int8#
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array3 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int8#
      -> int8#
      -> int8#
      -> char
      -> unit
    [@@zero_alloc]
  end
end

module Indexed_by_int16 : sig
  module Array1 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float

    val get_float16 : (float, float16_elt, c_layout) Bigarray.Array1.t -> int16# -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float#
    [@@zero_alloc]

    val get_float64 : (float, float64_elt, c_layout) Bigarray.Array1.t -> int16# -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int32_u
    [@@zero_alloc]

    val get_int32 : (int32, int32_elt, c_layout) Bigarray.Array1.t -> int16# -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int64_u
    [@@zero_alloc]

    val get_int64 : (int64, int64_elt, c_layout) Bigarray.Array1.t -> int16# -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int16# -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int16# -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int16# -> int -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> char
    [@@zero_alloc]

    val get_char : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t -> int16# -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int16#
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array2 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array2.t -> int16# -> int16# -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int16#
      -> int16#
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array3 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int16#
      -> int16#
      -> int16#
      -> char
      -> unit
    [@@zero_alloc]
  end
end

module Indexed_by_int32 : sig
  module Array1 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float

    val get_float16 : (float, float16_elt, c_layout) Bigarray.Array1.t -> int32_u -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int32_u
    [@@zero_alloc]

    val get_int32 : (int32, int32_elt, c_layout) Bigarray.Array1.t -> int32_u -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int64_u
    [@@zero_alloc]

    val get_int64 : (int64, int64_elt, c_layout) Bigarray.Array1.t -> int32_u -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int32_u -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int32_u -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int32_u -> int -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int32_u
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array2 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array2.t -> int32_u -> int32_u -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int32_u
      -> int32_u
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array3 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int32_u
      -> int32_u
      -> int32_u
      -> char
      -> unit
    [@@zero_alloc]
  end
end

module Indexed_by_int64 : sig
  module Array1 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float

    val get_float16 : (float, float16_elt, c_layout) Bigarray.Array1.t -> int64_u -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int32_u
    [@@zero_alloc]

    val get_int32 : (int32, int32_elt, c_layout) Bigarray.Array1.t -> int64_u -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int64_u
    [@@zero_alloc]

    val get_int64 : (int64, int64_elt, c_layout) Bigarray.Array1.t -> int64_u -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int64_u -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int64_u -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int : (int, int_elt, c_layout) Bigarray.Array1.t -> int64_u -> int -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> int64_u
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array2 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array2.t -> int64_u -> int64_u -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> int64_u
      -> int64_u
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array3 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> int64_u
      -> int64_u
      -> int64_u
      -> char
      -> unit
    [@@zero_alloc]
  end
end

module Indexed_by_nativeint : sig
  module Array1 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> nativeint_u -> int
    [@@zero_alloc]

    val get_int : (int, int_elt, c_layout) Bigarray.Array1.t -> nativeint_u -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int : (int, int_elt, c_layout) Bigarray.Array1.t -> nativeint_u -> int -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t
      -> nativeint_u
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array2 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t
      -> nativeint_u
      -> nativeint_u
      -> char
      -> unit
    [@@zero_alloc]
  end

  module Array3 : sig
    val unsafe_get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float

    val get_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float

    val unsafe_set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float
      -> unit
    [@@zero_alloc]

    val set_float16
      :  (float, float16_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float
      -> unit
    [@@zero_alloc]

    val unsafe_get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float32_u
    [@@zero_alloc]

    val get_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float32_u
    [@@zero_alloc]

    val unsafe_set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val set_float32
      :  (float, float32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float#
    [@@zero_alloc]

    val get_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float#
    [@@zero_alloc]

    val unsafe_set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float#
      -> unit
    [@@zero_alloc]

    val set_float64
      :  (float, float64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> float#
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_signed
      :  (int, int8_signed_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int8_unsigned
      :  (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_signed
      :  (int, int16_signed_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int16_unsigned
      :  (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int32_u
    [@@zero_alloc]

    val get_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val set_int32
      :  (int32, int32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int32_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int64_u
    [@@zero_alloc]

    val get_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val set_int64
      :  (int64, int64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int64_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val get_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
    [@@zero_alloc]

    val unsafe_set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val set_int
      :  (int, int_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> int
      -> unit
    [@@zero_alloc]

    val unsafe_get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
    [@@zero_alloc]

    val get_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
    [@@zero_alloc]

    val unsafe_set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val set_nativeint
      :  (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t

    val get_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t

    val unsafe_set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex32
      :  (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t

    val get_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t

    val unsafe_set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val set_complex64
      :  (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> Stdlib.Complex.t
      -> unit
    [@@zero_alloc]

    val unsafe_get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> char
    [@@zero_alloc]

    val get_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> char
    [@@zero_alloc]

    val unsafe_set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> char
      -> unit
    [@@zero_alloc]

    val set_char
      :  (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t
      -> nativeint_u
      -> nativeint_u
      -> nativeint_u
      -> char
      -> unit
    [@@zero_alloc]
  end
end
