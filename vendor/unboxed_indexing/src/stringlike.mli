@@ portable

open! Base
module Bigarray = Stdlib.Bigarray

(** This module exposes primitives for reading/writing unboxed numbers from the [string],
    [bytes], and [Bigstring.t] containers using unboxed indices. *)

type bigstring := (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

(*$ Unboxed_indexing_cinaps.Stringlike.generate Intf *)
module Bytes : sig
  external get_int8 : (bytes[@local_opt]) -> int -> int8# = "%caml_bytes_geti8#"
  external set_int8 : (bytes[@local_opt]) -> int -> int8# -> unit = "%caml_bytes_set8#"
  external unsafe_get_int8 : (bytes[@local_opt]) -> int -> int8# = "%caml_bytes_geti8u#"

  external unsafe_set_int8
    :  (bytes[@local_opt])
    -> int
    -> int8#
    -> unit
    = "%caml_bytes_set8u#"

  external get_int16 : (bytes[@local_opt]) -> int -> int16# = "%caml_bytes_geti16#"
  external set_int16 : (bytes[@local_opt]) -> int -> int16# -> unit = "%caml_bytes_set16#"

  external unsafe_get_int16
    :  (bytes[@local_opt])
    -> int
    -> int16#
    = "%caml_bytes_geti16u#"

  external unsafe_set_int16
    :  (bytes[@local_opt])
    -> int
    -> int16#
    -> unit
    = "%caml_bytes_set16u#"

  val get_int16_le : bytes @ local -> pos:int -> int16# [@@zero_alloc]
  val get_int16_be : bytes @ local -> pos:int -> int16# [@@zero_alloc]
  val set_int16_le : bytes @ local -> pos:int -> int16# -> unit [@@zero_alloc]
  val set_int16_be : bytes @ local -> pos:int -> int16# -> unit [@@zero_alloc]
  val unsafe_get_int16_le : bytes @ local -> pos:int -> int16# [@@zero_alloc]
  val unsafe_get_int16_be : bytes @ local -> pos:int -> int16# [@@zero_alloc]
  val unsafe_set_int16_le : bytes @ local -> pos:int -> int16# -> unit [@@zero_alloc]
  val unsafe_set_int16_be : bytes @ local -> pos:int -> int16# -> unit [@@zero_alloc]
  external get_int32 : (bytes[@local_opt]) -> int -> int32_u = "%caml_bytes_get32#"

  external set_int32
    :  (bytes[@local_opt])
    -> int
    -> int32_u
    -> unit
    = "%caml_bytes_set32#"

  external unsafe_get_int32
    :  (bytes[@local_opt])
    -> int
    -> int32_u
    = "%caml_bytes_get32u#"

  external unsafe_set_int32
    :  (bytes[@local_opt])
    -> int
    -> int32_u
    -> unit
    = "%caml_bytes_set32u#"

  val get_int32_le : bytes @ local -> pos:int -> int32_u [@@zero_alloc]
  val get_int32_be : bytes @ local -> pos:int -> int32_u [@@zero_alloc]
  val set_int32_le : bytes @ local -> pos:int -> int32_u -> unit [@@zero_alloc]
  val set_int32_be : bytes @ local -> pos:int -> int32_u -> unit [@@zero_alloc]
  val unsafe_get_int32_le : bytes @ local -> pos:int -> int32_u [@@zero_alloc]
  val unsafe_get_int32_be : bytes @ local -> pos:int -> int32_u [@@zero_alloc]
  val unsafe_set_int32_le : bytes @ local -> pos:int -> int32_u -> unit [@@zero_alloc]
  val unsafe_set_int32_be : bytes @ local -> pos:int -> int32_u -> unit [@@zero_alloc]
  external get_int64 : (bytes[@local_opt]) -> int -> int64_u = "%caml_bytes_get64#"

  external set_int64
    :  (bytes[@local_opt])
    -> int
    -> int64_u
    -> unit
    = "%caml_bytes_set64#"

  external unsafe_get_int64
    :  (bytes[@local_opt])
    -> int
    -> int64_u
    = "%caml_bytes_get64u#"

  external unsafe_set_int64
    :  (bytes[@local_opt])
    -> int
    -> int64_u
    -> unit
    = "%caml_bytes_set64u#"

  val get_int64_le : bytes @ local -> pos:int -> int64_u [@@zero_alloc]
  val get_int64_be : bytes @ local -> pos:int -> int64_u [@@zero_alloc]
  val set_int64_le : bytes @ local -> pos:int -> int64_u -> unit [@@zero_alloc]
  val set_int64_be : bytes @ local -> pos:int -> int64_u -> unit [@@zero_alloc]
  val unsafe_get_int64_le : bytes @ local -> pos:int -> int64_u [@@zero_alloc]
  val unsafe_get_int64_be : bytes @ local -> pos:int -> int64_u [@@zero_alloc]
  val unsafe_set_int64_le : bytes @ local -> pos:int -> int64_u -> unit [@@zero_alloc]
  val unsafe_set_int64_be : bytes @ local -> pos:int -> int64_u -> unit [@@zero_alloc]
  external get_float32 : (bytes[@local_opt]) -> int -> float32_u = "%caml_bytes_getf32#"

  external set_float32
    :  (bytes[@local_opt])
    -> int
    -> float32_u
    -> unit
    = "%caml_bytes_setf32#"

  external unsafe_get_float32
    :  (bytes[@local_opt])
    -> int
    -> float32_u
    = "%caml_bytes_getf32u#"

  external unsafe_set_float32
    :  (bytes[@local_opt])
    -> int
    -> float32_u
    -> unit
    = "%caml_bytes_setf32u#"

  module Indexed_by_int8 : sig
    external get_int8
      :  (bytes[@local_opt])
      -> int8#
      -> int8#
      = "%caml_bytes_geti8#_indexed_by_int8#"

    external set_int8
      :  (bytes[@local_opt])
      -> int8#
      -> int8#
      -> unit
      = "%caml_bytes_set8#_indexed_by_int8#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> int8#
      -> int8#
      = "%caml_bytes_geti8u#_indexed_by_int8#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> int8#
      -> int8#
      -> unit
      = "%caml_bytes_set8u#_indexed_by_int8#"

    external get_int16
      :  (bytes[@local_opt])
      -> int8#
      -> int16#
      = "%caml_bytes_geti16#_indexed_by_int8#"

    external set_int16
      :  (bytes[@local_opt])
      -> int8#
      -> int16#
      -> unit
      = "%caml_bytes_set16#_indexed_by_int8#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> int8#
      -> int16#
      = "%caml_bytes_geti16u#_indexed_by_int8#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> int8#
      -> int16#
      -> unit
      = "%caml_bytes_set16u#_indexed_by_int8#"

    val get_int16_le : bytes @ local -> pos:int8# -> int16# [@@zero_alloc]
    val get_int16_be : bytes @ local -> pos:int8# -> int16# [@@zero_alloc]
    val set_int16_le : bytes @ local -> pos:int8# -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bytes @ local -> pos:int8# -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bytes @ local -> pos:int8# -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bytes @ local -> pos:int8# -> int16# [@@zero_alloc]
    val unsafe_set_int16_le : bytes @ local -> pos:int8# -> int16# -> unit [@@zero_alloc]
    val unsafe_set_int16_be : bytes @ local -> pos:int8# -> int16# -> unit [@@zero_alloc]

    external get_int32
      :  (bytes[@local_opt])
      -> int8#
      -> int32_u
      = "%caml_bytes_get32#_indexed_by_int8#"

    external set_int32
      :  (bytes[@local_opt])
      -> int8#
      -> int32_u
      -> unit
      = "%caml_bytes_set32#_indexed_by_int8#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> int8#
      -> int32_u
      = "%caml_bytes_get32u#_indexed_by_int8#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> int8#
      -> int32_u
      -> unit
      = "%caml_bytes_set32u#_indexed_by_int8#"

    val get_int32_le : bytes @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val get_int32_be : bytes @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val set_int32_le : bytes @ local -> pos:int8# -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bytes @ local -> pos:int8# -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bytes @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bytes @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val unsafe_set_int32_le : bytes @ local -> pos:int8# -> int32_u -> unit [@@zero_alloc]
    val unsafe_set_int32_be : bytes @ local -> pos:int8# -> int32_u -> unit [@@zero_alloc]

    external get_int64
      :  (bytes[@local_opt])
      -> int8#
      -> int64_u
      = "%caml_bytes_get64#_indexed_by_int8#"

    external set_int64
      :  (bytes[@local_opt])
      -> int8#
      -> int64_u
      -> unit
      = "%caml_bytes_set64#_indexed_by_int8#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> int8#
      -> int64_u
      = "%caml_bytes_get64u#_indexed_by_int8#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> int8#
      -> int64_u
      -> unit
      = "%caml_bytes_set64u#_indexed_by_int8#"

    val get_int64_le : bytes @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val get_int64_be : bytes @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val set_int64_le : bytes @ local -> pos:int8# -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bytes @ local -> pos:int8# -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bytes @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bytes @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val unsafe_set_int64_le : bytes @ local -> pos:int8# -> int64_u -> unit [@@zero_alloc]
    val unsafe_set_int64_be : bytes @ local -> pos:int8# -> int64_u -> unit [@@zero_alloc]

    external get_float32
      :  (bytes[@local_opt])
      -> int8#
      -> float32_u
      = "%caml_bytes_getf32#_indexed_by_int8#"

    external set_float32
      :  (bytes[@local_opt])
      -> int8#
      -> float32_u
      -> unit
      = "%caml_bytes_setf32#_indexed_by_int8#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> int8#
      -> float32_u
      = "%caml_bytes_getf32u#_indexed_by_int8#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> int8#
      -> float32_u
      -> unit
      = "%caml_bytes_setf32u#_indexed_by_int8#"
  end

  module Indexed_by_int16 : sig
    external get_int8
      :  (bytes[@local_opt])
      -> int16#
      -> int8#
      = "%caml_bytes_geti8#_indexed_by_int16#"

    external set_int8
      :  (bytes[@local_opt])
      -> int16#
      -> int8#
      -> unit
      = "%caml_bytes_set8#_indexed_by_int16#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> int16#
      -> int8#
      = "%caml_bytes_geti8u#_indexed_by_int16#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> int16#
      -> int8#
      -> unit
      = "%caml_bytes_set8u#_indexed_by_int16#"

    external get_int16
      :  (bytes[@local_opt])
      -> int16#
      -> int16#
      = "%caml_bytes_geti16#_indexed_by_int16#"

    external set_int16
      :  (bytes[@local_opt])
      -> int16#
      -> int16#
      -> unit
      = "%caml_bytes_set16#_indexed_by_int16#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> int16#
      -> int16#
      = "%caml_bytes_geti16u#_indexed_by_int16#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> int16#
      -> int16#
      -> unit
      = "%caml_bytes_set16u#_indexed_by_int16#"

    val get_int16_le : bytes @ local -> pos:int16# -> int16# [@@zero_alloc]
    val get_int16_be : bytes @ local -> pos:int16# -> int16# [@@zero_alloc]
    val set_int16_le : bytes @ local -> pos:int16# -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bytes @ local -> pos:int16# -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bytes @ local -> pos:int16# -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bytes @ local -> pos:int16# -> int16# [@@zero_alloc]
    val unsafe_set_int16_le : bytes @ local -> pos:int16# -> int16# -> unit [@@zero_alloc]
    val unsafe_set_int16_be : bytes @ local -> pos:int16# -> int16# -> unit [@@zero_alloc]

    external get_int32
      :  (bytes[@local_opt])
      -> int16#
      -> int32_u
      = "%caml_bytes_get32#_indexed_by_int16#"

    external set_int32
      :  (bytes[@local_opt])
      -> int16#
      -> int32_u
      -> unit
      = "%caml_bytes_set32#_indexed_by_int16#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> int16#
      -> int32_u
      = "%caml_bytes_get32u#_indexed_by_int16#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> int16#
      -> int32_u
      -> unit
      = "%caml_bytes_set32u#_indexed_by_int16#"

    val get_int32_le : bytes @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val get_int32_be : bytes @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val set_int32_le : bytes @ local -> pos:int16# -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bytes @ local -> pos:int16# -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bytes @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bytes @ local -> pos:int16# -> int32_u [@@zero_alloc]

    val unsafe_set_int32_le : bytes @ local -> pos:int16# -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bytes @ local -> pos:int16# -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bytes[@local_opt])
      -> int16#
      -> int64_u
      = "%caml_bytes_get64#_indexed_by_int16#"

    external set_int64
      :  (bytes[@local_opt])
      -> int16#
      -> int64_u
      -> unit
      = "%caml_bytes_set64#_indexed_by_int16#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> int16#
      -> int64_u
      = "%caml_bytes_get64u#_indexed_by_int16#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> int16#
      -> int64_u
      -> unit
      = "%caml_bytes_set64u#_indexed_by_int16#"

    val get_int64_le : bytes @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val get_int64_be : bytes @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val set_int64_le : bytes @ local -> pos:int16# -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bytes @ local -> pos:int16# -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bytes @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bytes @ local -> pos:int16# -> int64_u [@@zero_alloc]

    val unsafe_set_int64_le : bytes @ local -> pos:int16# -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bytes @ local -> pos:int16# -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bytes[@local_opt])
      -> int16#
      -> float32_u
      = "%caml_bytes_getf32#_indexed_by_int16#"

    external set_float32
      :  (bytes[@local_opt])
      -> int16#
      -> float32_u
      -> unit
      = "%caml_bytes_setf32#_indexed_by_int16#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> int16#
      -> float32_u
      = "%caml_bytes_getf32u#_indexed_by_int16#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> int16#
      -> float32_u
      -> unit
      = "%caml_bytes_setf32u#_indexed_by_int16#"
  end

  module Indexed_by_int32 : sig
    external get_int8
      :  (bytes[@local_opt])
      -> int32_u
      -> int8#
      = "%caml_bytes_geti8#_indexed_by_int32#"

    external set_int8
      :  (bytes[@local_opt])
      -> int32_u
      -> int8#
      -> unit
      = "%caml_bytes_set8#_indexed_by_int32#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> int32_u
      -> int8#
      = "%caml_bytes_geti8u#_indexed_by_int32#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> int32_u
      -> int8#
      -> unit
      = "%caml_bytes_set8u#_indexed_by_int32#"

    external get_int16
      :  (bytes[@local_opt])
      -> int32_u
      -> int16#
      = "%caml_bytes_geti16#_indexed_by_int32#"

    external set_int16
      :  (bytes[@local_opt])
      -> int32_u
      -> int16#
      -> unit
      = "%caml_bytes_set16#_indexed_by_int32#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> int32_u
      -> int16#
      = "%caml_bytes_geti16u#_indexed_by_int32#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> int32_u
      -> int16#
      -> unit
      = "%caml_bytes_set16u#_indexed_by_int32#"

    val get_int16_le : bytes @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val get_int16_be : bytes @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val set_int16_le : bytes @ local -> pos:int32_u -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bytes @ local -> pos:int32_u -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bytes @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bytes @ local -> pos:int32_u -> int16# [@@zero_alloc]

    val unsafe_set_int16_le : bytes @ local -> pos:int32_u -> int16# -> unit
    [@@zero_alloc]

    val unsafe_set_int16_be : bytes @ local -> pos:int32_u -> int16# -> unit
    [@@zero_alloc]

    external get_int32
      :  (bytes[@local_opt])
      -> int32_u
      -> int32_u
      = "%caml_bytes_get32#_indexed_by_int32#"

    external set_int32
      :  (bytes[@local_opt])
      -> int32_u
      -> int32_u
      -> unit
      = "%caml_bytes_set32#_indexed_by_int32#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> int32_u
      -> int32_u
      = "%caml_bytes_get32u#_indexed_by_int32#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> int32_u
      -> int32_u
      -> unit
      = "%caml_bytes_set32u#_indexed_by_int32#"

    val get_int32_le : bytes @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val get_int32_be : bytes @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val set_int32_le : bytes @ local -> pos:int32_u -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bytes @ local -> pos:int32_u -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bytes @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bytes @ local -> pos:int32_u -> int32_u [@@zero_alloc]

    val unsafe_set_int32_le : bytes @ local -> pos:int32_u -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bytes @ local -> pos:int32_u -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bytes[@local_opt])
      -> int32_u
      -> int64_u
      = "%caml_bytes_get64#_indexed_by_int32#"

    external set_int64
      :  (bytes[@local_opt])
      -> int32_u
      -> int64_u
      -> unit
      = "%caml_bytes_set64#_indexed_by_int32#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> int32_u
      -> int64_u
      = "%caml_bytes_get64u#_indexed_by_int32#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> int32_u
      -> int64_u
      -> unit
      = "%caml_bytes_set64u#_indexed_by_int32#"

    val get_int64_le : bytes @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val get_int64_be : bytes @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val set_int64_le : bytes @ local -> pos:int32_u -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bytes @ local -> pos:int32_u -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bytes @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bytes @ local -> pos:int32_u -> int64_u [@@zero_alloc]

    val unsafe_set_int64_le : bytes @ local -> pos:int32_u -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bytes @ local -> pos:int32_u -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bytes[@local_opt])
      -> int32_u
      -> float32_u
      = "%caml_bytes_getf32#_indexed_by_int32#"

    external set_float32
      :  (bytes[@local_opt])
      -> int32_u
      -> float32_u
      -> unit
      = "%caml_bytes_setf32#_indexed_by_int32#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> int32_u
      -> float32_u
      = "%caml_bytes_getf32u#_indexed_by_int32#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> int32_u
      -> float32_u
      -> unit
      = "%caml_bytes_setf32u#_indexed_by_int32#"
  end

  module Indexed_by_int64 : sig
    external get_int8
      :  (bytes[@local_opt])
      -> int64_u
      -> int8#
      = "%caml_bytes_geti8#_indexed_by_int64#"

    external set_int8
      :  (bytes[@local_opt])
      -> int64_u
      -> int8#
      -> unit
      = "%caml_bytes_set8#_indexed_by_int64#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> int64_u
      -> int8#
      = "%caml_bytes_geti8u#_indexed_by_int64#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> int64_u
      -> int8#
      -> unit
      = "%caml_bytes_set8u#_indexed_by_int64#"

    external get_int16
      :  (bytes[@local_opt])
      -> int64_u
      -> int16#
      = "%caml_bytes_geti16#_indexed_by_int64#"

    external set_int16
      :  (bytes[@local_opt])
      -> int64_u
      -> int16#
      -> unit
      = "%caml_bytes_set16#_indexed_by_int64#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> int64_u
      -> int16#
      = "%caml_bytes_geti16u#_indexed_by_int64#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> int64_u
      -> int16#
      -> unit
      = "%caml_bytes_set16u#_indexed_by_int64#"

    val get_int16_le : bytes @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val get_int16_be : bytes @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val set_int16_le : bytes @ local -> pos:int64_u -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bytes @ local -> pos:int64_u -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bytes @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bytes @ local -> pos:int64_u -> int16# [@@zero_alloc]

    val unsafe_set_int16_le : bytes @ local -> pos:int64_u -> int16# -> unit
    [@@zero_alloc]

    val unsafe_set_int16_be : bytes @ local -> pos:int64_u -> int16# -> unit
    [@@zero_alloc]

    external get_int32
      :  (bytes[@local_opt])
      -> int64_u
      -> int32_u
      = "%caml_bytes_get32#_indexed_by_int64#"

    external set_int32
      :  (bytes[@local_opt])
      -> int64_u
      -> int32_u
      -> unit
      = "%caml_bytes_set32#_indexed_by_int64#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> int64_u
      -> int32_u
      = "%caml_bytes_get32u#_indexed_by_int64#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> int64_u
      -> int32_u
      -> unit
      = "%caml_bytes_set32u#_indexed_by_int64#"

    val get_int32_le : bytes @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val get_int32_be : bytes @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val set_int32_le : bytes @ local -> pos:int64_u -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bytes @ local -> pos:int64_u -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bytes @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bytes @ local -> pos:int64_u -> int32_u [@@zero_alloc]

    val unsafe_set_int32_le : bytes @ local -> pos:int64_u -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bytes @ local -> pos:int64_u -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bytes[@local_opt])
      -> int64_u
      -> int64_u
      = "%caml_bytes_get64#_indexed_by_int64#"

    external set_int64
      :  (bytes[@local_opt])
      -> int64_u
      -> int64_u
      -> unit
      = "%caml_bytes_set64#_indexed_by_int64#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> int64_u
      -> int64_u
      = "%caml_bytes_get64u#_indexed_by_int64#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> int64_u
      -> int64_u
      -> unit
      = "%caml_bytes_set64u#_indexed_by_int64#"

    val get_int64_le : bytes @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val get_int64_be : bytes @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val set_int64_le : bytes @ local -> pos:int64_u -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bytes @ local -> pos:int64_u -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bytes @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bytes @ local -> pos:int64_u -> int64_u [@@zero_alloc]

    val unsafe_set_int64_le : bytes @ local -> pos:int64_u -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bytes @ local -> pos:int64_u -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bytes[@local_opt])
      -> int64_u
      -> float32_u
      = "%caml_bytes_getf32#_indexed_by_int64#"

    external set_float32
      :  (bytes[@local_opt])
      -> int64_u
      -> float32_u
      -> unit
      = "%caml_bytes_setf32#_indexed_by_int64#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> int64_u
      -> float32_u
      = "%caml_bytes_getf32u#_indexed_by_int64#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> int64_u
      -> float32_u
      -> unit
      = "%caml_bytes_setf32u#_indexed_by_int64#"
  end

  module Indexed_by_nativeint : sig
    external get_int8
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int8#
      = "%caml_bytes_geti8#_indexed_by_nativeint#"

    external set_int8
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int8#
      -> unit
      = "%caml_bytes_set8#_indexed_by_nativeint#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int8#
      = "%caml_bytes_geti8u#_indexed_by_nativeint#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int8#
      -> unit
      = "%caml_bytes_set8u#_indexed_by_nativeint#"

    external get_int16
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int16#
      = "%caml_bytes_geti16#_indexed_by_nativeint#"

    external set_int16
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int16#
      -> unit
      = "%caml_bytes_set16#_indexed_by_nativeint#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int16#
      = "%caml_bytes_geti16u#_indexed_by_nativeint#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int16#
      -> unit
      = "%caml_bytes_set16u#_indexed_by_nativeint#"

    val get_int16_le : bytes @ local -> pos:nativeint_u -> int16# [@@zero_alloc]
    val get_int16_be : bytes @ local -> pos:nativeint_u -> int16# [@@zero_alloc]
    val set_int16_le : bytes @ local -> pos:nativeint_u -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bytes @ local -> pos:nativeint_u -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bytes @ local -> pos:nativeint_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bytes @ local -> pos:nativeint_u -> int16# [@@zero_alloc]

    val unsafe_set_int16_le : bytes @ local -> pos:nativeint_u -> int16# -> unit
    [@@zero_alloc]

    val unsafe_set_int16_be : bytes @ local -> pos:nativeint_u -> int16# -> unit
    [@@zero_alloc]

    external get_int32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int32_u
      = "%caml_bytes_get32#_indexed_by_nativeint#"

    external set_int32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int32_u
      -> unit
      = "%caml_bytes_set32#_indexed_by_nativeint#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int32_u
      = "%caml_bytes_get32u#_indexed_by_nativeint#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int32_u
      -> unit
      = "%caml_bytes_set32u#_indexed_by_nativeint#"

    val get_int32_le : bytes @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]
    val get_int32_be : bytes @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]
    val set_int32_le : bytes @ local -> pos:nativeint_u -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bytes @ local -> pos:nativeint_u -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bytes @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bytes @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]

    val unsafe_set_int32_le : bytes @ local -> pos:nativeint_u -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bytes @ local -> pos:nativeint_u -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int64_u
      = "%caml_bytes_get64#_indexed_by_nativeint#"

    external set_int64
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int64_u
      -> unit
      = "%caml_bytes_set64#_indexed_by_nativeint#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int64_u
      = "%caml_bytes_get64u#_indexed_by_nativeint#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int64_u
      -> unit
      = "%caml_bytes_set64u#_indexed_by_nativeint#"

    val get_int64_le : bytes @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]
    val get_int64_be : bytes @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]
    val set_int64_le : bytes @ local -> pos:nativeint_u -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bytes @ local -> pos:nativeint_u -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bytes @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bytes @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]

    val unsafe_set_int64_le : bytes @ local -> pos:nativeint_u -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bytes @ local -> pos:nativeint_u -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> float32_u
      = "%caml_bytes_getf32#_indexed_by_nativeint#"

    external set_float32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> float32_u
      -> unit
      = "%caml_bytes_setf32#_indexed_by_nativeint#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> float32_u
      = "%caml_bytes_getf32u#_indexed_by_nativeint#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> float32_u
      -> unit
      = "%caml_bytes_setf32u#_indexed_by_nativeint#"
  end
end

module String : sig
  external get_int8 : (string[@local_opt]) -> int -> int8# = "%caml_string_geti8#"
  external unsafe_get_int8 : (string[@local_opt]) -> int -> int8# = "%caml_string_geti8u#"
  external get_int16 : (string[@local_opt]) -> int -> int16# = "%caml_string_geti16#"

  external unsafe_get_int16
    :  (string[@local_opt])
    -> int
    -> int16#
    = "%caml_string_geti16u#"

  val get_int16_le : string @ local -> pos:int -> int16# [@@zero_alloc]
  val get_int16_be : string @ local -> pos:int -> int16# [@@zero_alloc]
  val unsafe_get_int16_le : string @ local -> pos:int -> int16# [@@zero_alloc]
  val unsafe_get_int16_be : string @ local -> pos:int -> int16# [@@zero_alloc]
  external get_int32 : (string[@local_opt]) -> int -> int32_u = "%caml_string_get32#"

  external unsafe_get_int32
    :  (string[@local_opt])
    -> int
    -> int32_u
    = "%caml_string_get32u#"

  val get_int32_le : string @ local -> pos:int -> int32_u [@@zero_alloc]
  val get_int32_be : string @ local -> pos:int -> int32_u [@@zero_alloc]
  val unsafe_get_int32_le : string @ local -> pos:int -> int32_u [@@zero_alloc]
  val unsafe_get_int32_be : string @ local -> pos:int -> int32_u [@@zero_alloc]
  external get_int64 : (string[@local_opt]) -> int -> int64_u = "%caml_string_get64#"

  external unsafe_get_int64
    :  (string[@local_opt])
    -> int
    -> int64_u
    = "%caml_string_get64u#"

  val get_int64_le : string @ local -> pos:int -> int64_u [@@zero_alloc]
  val get_int64_be : string @ local -> pos:int -> int64_u [@@zero_alloc]
  val unsafe_get_int64_le : string @ local -> pos:int -> int64_u [@@zero_alloc]
  val unsafe_get_int64_be : string @ local -> pos:int -> int64_u [@@zero_alloc]
  external get_float32 : (string[@local_opt]) -> int -> float32_u = "%caml_string_getf32#"

  external unsafe_get_float32
    :  (string[@local_opt])
    -> int
    -> float32_u
    = "%caml_string_getf32u#"

  module Indexed_by_int8 : sig
    external get_int8
      :  (string[@local_opt])
      -> int8#
      -> int8#
      = "%caml_string_geti8#_indexed_by_int8#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> int8#
      -> int8#
      = "%caml_string_geti8u#_indexed_by_int8#"

    external get_int16
      :  (string[@local_opt])
      -> int8#
      -> int16#
      = "%caml_string_geti16#_indexed_by_int8#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> int8#
      -> int16#
      = "%caml_string_geti16u#_indexed_by_int8#"

    val get_int16_le : string @ local -> pos:int8# -> int16# [@@zero_alloc]
    val get_int16_be : string @ local -> pos:int8# -> int16# [@@zero_alloc]
    val unsafe_get_int16_le : string @ local -> pos:int8# -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : string @ local -> pos:int8# -> int16# [@@zero_alloc]

    external get_int32
      :  (string[@local_opt])
      -> int8#
      -> int32_u
      = "%caml_string_get32#_indexed_by_int8#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> int8#
      -> int32_u
      = "%caml_string_get32u#_indexed_by_int8#"

    val get_int32_le : string @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val get_int32_be : string @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val unsafe_get_int32_le : string @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : string @ local -> pos:int8# -> int32_u [@@zero_alloc]

    external get_int64
      :  (string[@local_opt])
      -> int8#
      -> int64_u
      = "%caml_string_get64#_indexed_by_int8#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> int8#
      -> int64_u
      = "%caml_string_get64u#_indexed_by_int8#"

    val get_int64_le : string @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val get_int64_be : string @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val unsafe_get_int64_le : string @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : string @ local -> pos:int8# -> int64_u [@@zero_alloc]

    external get_float32
      :  (string[@local_opt])
      -> int8#
      -> float32_u
      = "%caml_string_getf32#_indexed_by_int8#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> int8#
      -> float32_u
      = "%caml_string_getf32u#_indexed_by_int8#"
  end

  module Indexed_by_int16 : sig
    external get_int8
      :  (string[@local_opt])
      -> int16#
      -> int8#
      = "%caml_string_geti8#_indexed_by_int16#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> int16#
      -> int8#
      = "%caml_string_geti8u#_indexed_by_int16#"

    external get_int16
      :  (string[@local_opt])
      -> int16#
      -> int16#
      = "%caml_string_geti16#_indexed_by_int16#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> int16#
      -> int16#
      = "%caml_string_geti16u#_indexed_by_int16#"

    val get_int16_le : string @ local -> pos:int16# -> int16# [@@zero_alloc]
    val get_int16_be : string @ local -> pos:int16# -> int16# [@@zero_alloc]
    val unsafe_get_int16_le : string @ local -> pos:int16# -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : string @ local -> pos:int16# -> int16# [@@zero_alloc]

    external get_int32
      :  (string[@local_opt])
      -> int16#
      -> int32_u
      = "%caml_string_get32#_indexed_by_int16#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> int16#
      -> int32_u
      = "%caml_string_get32u#_indexed_by_int16#"

    val get_int32_le : string @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val get_int32_be : string @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val unsafe_get_int32_le : string @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : string @ local -> pos:int16# -> int32_u [@@zero_alloc]

    external get_int64
      :  (string[@local_opt])
      -> int16#
      -> int64_u
      = "%caml_string_get64#_indexed_by_int16#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> int16#
      -> int64_u
      = "%caml_string_get64u#_indexed_by_int16#"

    val get_int64_le : string @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val get_int64_be : string @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val unsafe_get_int64_le : string @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : string @ local -> pos:int16# -> int64_u [@@zero_alloc]

    external get_float32
      :  (string[@local_opt])
      -> int16#
      -> float32_u
      = "%caml_string_getf32#_indexed_by_int16#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> int16#
      -> float32_u
      = "%caml_string_getf32u#_indexed_by_int16#"
  end

  module Indexed_by_int32 : sig
    external get_int8
      :  (string[@local_opt])
      -> int32_u
      -> int8#
      = "%caml_string_geti8#_indexed_by_int32#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> int32_u
      -> int8#
      = "%caml_string_geti8u#_indexed_by_int32#"

    external get_int16
      :  (string[@local_opt])
      -> int32_u
      -> int16#
      = "%caml_string_geti16#_indexed_by_int32#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> int32_u
      -> int16#
      = "%caml_string_geti16u#_indexed_by_int32#"

    val get_int16_le : string @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val get_int16_be : string @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_le : string @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : string @ local -> pos:int32_u -> int16# [@@zero_alloc]

    external get_int32
      :  (string[@local_opt])
      -> int32_u
      -> int32_u
      = "%caml_string_get32#_indexed_by_int32#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> int32_u
      -> int32_u
      = "%caml_string_get32u#_indexed_by_int32#"

    val get_int32_le : string @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val get_int32_be : string @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_le : string @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : string @ local -> pos:int32_u -> int32_u [@@zero_alloc]

    external get_int64
      :  (string[@local_opt])
      -> int32_u
      -> int64_u
      = "%caml_string_get64#_indexed_by_int32#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> int32_u
      -> int64_u
      = "%caml_string_get64u#_indexed_by_int32#"

    val get_int64_le : string @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val get_int64_be : string @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_le : string @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : string @ local -> pos:int32_u -> int64_u [@@zero_alloc]

    external get_float32
      :  (string[@local_opt])
      -> int32_u
      -> float32_u
      = "%caml_string_getf32#_indexed_by_int32#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> int32_u
      -> float32_u
      = "%caml_string_getf32u#_indexed_by_int32#"
  end

  module Indexed_by_int64 : sig
    external get_int8
      :  (string[@local_opt])
      -> int64_u
      -> int8#
      = "%caml_string_geti8#_indexed_by_int64#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> int64_u
      -> int8#
      = "%caml_string_geti8u#_indexed_by_int64#"

    external get_int16
      :  (string[@local_opt])
      -> int64_u
      -> int16#
      = "%caml_string_geti16#_indexed_by_int64#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> int64_u
      -> int16#
      = "%caml_string_geti16u#_indexed_by_int64#"

    val get_int16_le : string @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val get_int16_be : string @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_le : string @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : string @ local -> pos:int64_u -> int16# [@@zero_alloc]

    external get_int32
      :  (string[@local_opt])
      -> int64_u
      -> int32_u
      = "%caml_string_get32#_indexed_by_int64#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> int64_u
      -> int32_u
      = "%caml_string_get32u#_indexed_by_int64#"

    val get_int32_le : string @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val get_int32_be : string @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_le : string @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : string @ local -> pos:int64_u -> int32_u [@@zero_alloc]

    external get_int64
      :  (string[@local_opt])
      -> int64_u
      -> int64_u
      = "%caml_string_get64#_indexed_by_int64#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> int64_u
      -> int64_u
      = "%caml_string_get64u#_indexed_by_int64#"

    val get_int64_le : string @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val get_int64_be : string @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_le : string @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : string @ local -> pos:int64_u -> int64_u [@@zero_alloc]

    external get_float32
      :  (string[@local_opt])
      -> int64_u
      -> float32_u
      = "%caml_string_getf32#_indexed_by_int64#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> int64_u
      -> float32_u
      = "%caml_string_getf32u#_indexed_by_int64#"
  end

  module Indexed_by_nativeint : sig
    external get_int8
      :  (string[@local_opt])
      -> nativeint_u
      -> int8#
      = "%caml_string_geti8#_indexed_by_nativeint#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> nativeint_u
      -> int8#
      = "%caml_string_geti8u#_indexed_by_nativeint#"

    external get_int16
      :  (string[@local_opt])
      -> nativeint_u
      -> int16#
      = "%caml_string_geti16#_indexed_by_nativeint#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> nativeint_u
      -> int16#
      = "%caml_string_geti16u#_indexed_by_nativeint#"

    val get_int16_le : string @ local -> pos:nativeint_u -> int16# [@@zero_alloc]
    val get_int16_be : string @ local -> pos:nativeint_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_le : string @ local -> pos:nativeint_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : string @ local -> pos:nativeint_u -> int16# [@@zero_alloc]

    external get_int32
      :  (string[@local_opt])
      -> nativeint_u
      -> int32_u
      = "%caml_string_get32#_indexed_by_nativeint#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> nativeint_u
      -> int32_u
      = "%caml_string_get32u#_indexed_by_nativeint#"

    val get_int32_le : string @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]
    val get_int32_be : string @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_le : string @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : string @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]

    external get_int64
      :  (string[@local_opt])
      -> nativeint_u
      -> int64_u
      = "%caml_string_get64#_indexed_by_nativeint#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> nativeint_u
      -> int64_u
      = "%caml_string_get64u#_indexed_by_nativeint#"

    val get_int64_le : string @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]
    val get_int64_be : string @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_le : string @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : string @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]

    external get_float32
      :  (string[@local_opt])
      -> nativeint_u
      -> float32_u
      = "%caml_string_getf32#_indexed_by_nativeint#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> nativeint_u
      -> float32_u
      = "%caml_string_getf32u#_indexed_by_nativeint#"
  end
end

module Bigstring : sig
  external get_int8 : (bigstring[@local_opt]) -> int -> int8# = "%caml_bigstring_geti8#"

  external set_int8
    :  (bigstring[@local_opt])
    -> int
    -> int8#
    -> unit
    = "%caml_bigstring_set8#"

  external unsafe_get_int8
    :  (bigstring[@local_opt])
    -> int
    -> int8#
    = "%caml_bigstring_geti8u#"

  external unsafe_set_int8
    :  (bigstring[@local_opt])
    -> int
    -> int8#
    -> unit
    = "%caml_bigstring_set8u#"

  external get_int16
    :  (bigstring[@local_opt])
    -> int
    -> int16#
    = "%caml_bigstring_geti16#"

  external set_int16
    :  (bigstring[@local_opt])
    -> int
    -> int16#
    -> unit
    = "%caml_bigstring_set16#"

  external unsafe_get_int16
    :  (bigstring[@local_opt])
    -> int
    -> int16#
    = "%caml_bigstring_geti16u#"

  external unsafe_set_int16
    :  (bigstring[@local_opt])
    -> int
    -> int16#
    -> unit
    = "%caml_bigstring_set16u#"

  val get_int16_le : bigstring @ local -> pos:int -> int16# [@@zero_alloc]
  val get_int16_be : bigstring @ local -> pos:int -> int16# [@@zero_alloc]
  val set_int16_le : bigstring @ local -> pos:int -> int16# -> unit [@@zero_alloc]
  val set_int16_be : bigstring @ local -> pos:int -> int16# -> unit [@@zero_alloc]
  val unsafe_get_int16_le : bigstring @ local -> pos:int -> int16# [@@zero_alloc]
  val unsafe_get_int16_be : bigstring @ local -> pos:int -> int16# [@@zero_alloc]
  val unsafe_set_int16_le : bigstring @ local -> pos:int -> int16# -> unit [@@zero_alloc]
  val unsafe_set_int16_be : bigstring @ local -> pos:int -> int16# -> unit [@@zero_alloc]

  external get_int32
    :  (bigstring[@local_opt])
    -> int
    -> int32_u
    = "%caml_bigstring_get32#"

  external set_int32
    :  (bigstring[@local_opt])
    -> int
    -> int32_u
    -> unit
    = "%caml_bigstring_set32#"

  external unsafe_get_int32
    :  (bigstring[@local_opt])
    -> int
    -> int32_u
    = "%caml_bigstring_get32u#"

  external unsafe_set_int32
    :  (bigstring[@local_opt])
    -> int
    -> int32_u
    -> unit
    = "%caml_bigstring_set32u#"

  val get_int32_le : bigstring @ local -> pos:int -> int32_u [@@zero_alloc]
  val get_int32_be : bigstring @ local -> pos:int -> int32_u [@@zero_alloc]
  val set_int32_le : bigstring @ local -> pos:int -> int32_u -> unit [@@zero_alloc]
  val set_int32_be : bigstring @ local -> pos:int -> int32_u -> unit [@@zero_alloc]
  val unsafe_get_int32_le : bigstring @ local -> pos:int -> int32_u [@@zero_alloc]
  val unsafe_get_int32_be : bigstring @ local -> pos:int -> int32_u [@@zero_alloc]
  val unsafe_set_int32_le : bigstring @ local -> pos:int -> int32_u -> unit [@@zero_alloc]
  val unsafe_set_int32_be : bigstring @ local -> pos:int -> int32_u -> unit [@@zero_alloc]

  external get_int64
    :  (bigstring[@local_opt])
    -> int
    -> int64_u
    = "%caml_bigstring_get64#"

  external set_int64
    :  (bigstring[@local_opt])
    -> int
    -> int64_u
    -> unit
    = "%caml_bigstring_set64#"

  external unsafe_get_int64
    :  (bigstring[@local_opt])
    -> int
    -> int64_u
    = "%caml_bigstring_get64u#"

  external unsafe_set_int64
    :  (bigstring[@local_opt])
    -> int
    -> int64_u
    -> unit
    = "%caml_bigstring_set64u#"

  val get_int64_le : bigstring @ local -> pos:int -> int64_u [@@zero_alloc]
  val get_int64_be : bigstring @ local -> pos:int -> int64_u [@@zero_alloc]
  val set_int64_le : bigstring @ local -> pos:int -> int64_u -> unit [@@zero_alloc]
  val set_int64_be : bigstring @ local -> pos:int -> int64_u -> unit [@@zero_alloc]
  val unsafe_get_int64_le : bigstring @ local -> pos:int -> int64_u [@@zero_alloc]
  val unsafe_get_int64_be : bigstring @ local -> pos:int -> int64_u [@@zero_alloc]
  val unsafe_set_int64_le : bigstring @ local -> pos:int -> int64_u -> unit [@@zero_alloc]
  val unsafe_set_int64_be : bigstring @ local -> pos:int -> int64_u -> unit [@@zero_alloc]

  external get_float32
    :  (bigstring[@local_opt])
    -> int
    -> float32_u
    = "%caml_bigstring_getf32#"

  external set_float32
    :  (bigstring[@local_opt])
    -> int
    -> float32_u
    -> unit
    = "%caml_bigstring_setf32#"

  external unsafe_get_float32
    :  (bigstring[@local_opt])
    -> int
    -> float32_u
    = "%caml_bigstring_getf32u#"

  external unsafe_set_float32
    :  (bigstring[@local_opt])
    -> int
    -> float32_u
    -> unit
    = "%caml_bigstring_setf32u#"

  module Indexed_by_int8 : sig
    external get_int8
      :  (bigstring[@local_opt])
      -> int8#
      -> int8#
      = "%caml_bigstring_geti8#_indexed_by_int8#"

    external set_int8
      :  (bigstring[@local_opt])
      -> int8#
      -> int8#
      -> unit
      = "%caml_bigstring_set8#_indexed_by_int8#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> int8#
      -> int8#
      = "%caml_bigstring_geti8u#_indexed_by_int8#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> int8#
      -> int8#
      -> unit
      = "%caml_bigstring_set8u#_indexed_by_int8#"

    external get_int16
      :  (bigstring[@local_opt])
      -> int8#
      -> int16#
      = "%caml_bigstring_geti16#_indexed_by_int8#"

    external set_int16
      :  (bigstring[@local_opt])
      -> int8#
      -> int16#
      -> unit
      = "%caml_bigstring_set16#_indexed_by_int8#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> int8#
      -> int16#
      = "%caml_bigstring_geti16u#_indexed_by_int8#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> int8#
      -> int16#
      -> unit
      = "%caml_bigstring_set16u#_indexed_by_int8#"

    val get_int16_le : bigstring @ local -> pos:int8# -> int16# [@@zero_alloc]
    val get_int16_be : bigstring @ local -> pos:int8# -> int16# [@@zero_alloc]
    val set_int16_le : bigstring @ local -> pos:int8# -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bigstring @ local -> pos:int8# -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bigstring @ local -> pos:int8# -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bigstring @ local -> pos:int8# -> int16# [@@zero_alloc]

    val unsafe_set_int16_le : bigstring @ local -> pos:int8# -> int16# -> unit
    [@@zero_alloc]

    val unsafe_set_int16_be : bigstring @ local -> pos:int8# -> int16# -> unit
    [@@zero_alloc]

    external get_int32
      :  (bigstring[@local_opt])
      -> int8#
      -> int32_u
      = "%caml_bigstring_get32#_indexed_by_int8#"

    external set_int32
      :  (bigstring[@local_opt])
      -> int8#
      -> int32_u
      -> unit
      = "%caml_bigstring_set32#_indexed_by_int8#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> int8#
      -> int32_u
      = "%caml_bigstring_get32u#_indexed_by_int8#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> int8#
      -> int32_u
      -> unit
      = "%caml_bigstring_set32u#_indexed_by_int8#"

    val get_int32_le : bigstring @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val get_int32_be : bigstring @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val set_int32_le : bigstring @ local -> pos:int8# -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bigstring @ local -> pos:int8# -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bigstring @ local -> pos:int8# -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bigstring @ local -> pos:int8# -> int32_u [@@zero_alloc]

    val unsafe_set_int32_le : bigstring @ local -> pos:int8# -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bigstring @ local -> pos:int8# -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bigstring[@local_opt])
      -> int8#
      -> int64_u
      = "%caml_bigstring_get64#_indexed_by_int8#"

    external set_int64
      :  (bigstring[@local_opt])
      -> int8#
      -> int64_u
      -> unit
      = "%caml_bigstring_set64#_indexed_by_int8#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> int8#
      -> int64_u
      = "%caml_bigstring_get64u#_indexed_by_int8#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> int8#
      -> int64_u
      -> unit
      = "%caml_bigstring_set64u#_indexed_by_int8#"

    val get_int64_le : bigstring @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val get_int64_be : bigstring @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val set_int64_le : bigstring @ local -> pos:int8# -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bigstring @ local -> pos:int8# -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bigstring @ local -> pos:int8# -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bigstring @ local -> pos:int8# -> int64_u [@@zero_alloc]

    val unsafe_set_int64_le : bigstring @ local -> pos:int8# -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bigstring @ local -> pos:int8# -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bigstring[@local_opt])
      -> int8#
      -> float32_u
      = "%caml_bigstring_getf32#_indexed_by_int8#"

    external set_float32
      :  (bigstring[@local_opt])
      -> int8#
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32#_indexed_by_int8#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> int8#
      -> float32_u
      = "%caml_bigstring_getf32u#_indexed_by_int8#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> int8#
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32u#_indexed_by_int8#"
  end

  module Indexed_by_int16 : sig
    external get_int8
      :  (bigstring[@local_opt])
      -> int16#
      -> int8#
      = "%caml_bigstring_geti8#_indexed_by_int16#"

    external set_int8
      :  (bigstring[@local_opt])
      -> int16#
      -> int8#
      -> unit
      = "%caml_bigstring_set8#_indexed_by_int16#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> int16#
      -> int8#
      = "%caml_bigstring_geti8u#_indexed_by_int16#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> int16#
      -> int8#
      -> unit
      = "%caml_bigstring_set8u#_indexed_by_int16#"

    external get_int16
      :  (bigstring[@local_opt])
      -> int16#
      -> int16#
      = "%caml_bigstring_geti16#_indexed_by_int16#"

    external set_int16
      :  (bigstring[@local_opt])
      -> int16#
      -> int16#
      -> unit
      = "%caml_bigstring_set16#_indexed_by_int16#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> int16#
      -> int16#
      = "%caml_bigstring_geti16u#_indexed_by_int16#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> int16#
      -> int16#
      -> unit
      = "%caml_bigstring_set16u#_indexed_by_int16#"

    val get_int16_le : bigstring @ local -> pos:int16# -> int16# [@@zero_alloc]
    val get_int16_be : bigstring @ local -> pos:int16# -> int16# [@@zero_alloc]
    val set_int16_le : bigstring @ local -> pos:int16# -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bigstring @ local -> pos:int16# -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bigstring @ local -> pos:int16# -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bigstring @ local -> pos:int16# -> int16# [@@zero_alloc]

    val unsafe_set_int16_le : bigstring @ local -> pos:int16# -> int16# -> unit
    [@@zero_alloc]

    val unsafe_set_int16_be : bigstring @ local -> pos:int16# -> int16# -> unit
    [@@zero_alloc]

    external get_int32
      :  (bigstring[@local_opt])
      -> int16#
      -> int32_u
      = "%caml_bigstring_get32#_indexed_by_int16#"

    external set_int32
      :  (bigstring[@local_opt])
      -> int16#
      -> int32_u
      -> unit
      = "%caml_bigstring_set32#_indexed_by_int16#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> int16#
      -> int32_u
      = "%caml_bigstring_get32u#_indexed_by_int16#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> int16#
      -> int32_u
      -> unit
      = "%caml_bigstring_set32u#_indexed_by_int16#"

    val get_int32_le : bigstring @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val get_int32_be : bigstring @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val set_int32_le : bigstring @ local -> pos:int16# -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bigstring @ local -> pos:int16# -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bigstring @ local -> pos:int16# -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bigstring @ local -> pos:int16# -> int32_u [@@zero_alloc]

    val unsafe_set_int32_le : bigstring @ local -> pos:int16# -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bigstring @ local -> pos:int16# -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bigstring[@local_opt])
      -> int16#
      -> int64_u
      = "%caml_bigstring_get64#_indexed_by_int16#"

    external set_int64
      :  (bigstring[@local_opt])
      -> int16#
      -> int64_u
      -> unit
      = "%caml_bigstring_set64#_indexed_by_int16#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> int16#
      -> int64_u
      = "%caml_bigstring_get64u#_indexed_by_int16#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> int16#
      -> int64_u
      -> unit
      = "%caml_bigstring_set64u#_indexed_by_int16#"

    val get_int64_le : bigstring @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val get_int64_be : bigstring @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val set_int64_le : bigstring @ local -> pos:int16# -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bigstring @ local -> pos:int16# -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bigstring @ local -> pos:int16# -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bigstring @ local -> pos:int16# -> int64_u [@@zero_alloc]

    val unsafe_set_int64_le : bigstring @ local -> pos:int16# -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bigstring @ local -> pos:int16# -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bigstring[@local_opt])
      -> int16#
      -> float32_u
      = "%caml_bigstring_getf32#_indexed_by_int16#"

    external set_float32
      :  (bigstring[@local_opt])
      -> int16#
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32#_indexed_by_int16#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> int16#
      -> float32_u
      = "%caml_bigstring_getf32u#_indexed_by_int16#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> int16#
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32u#_indexed_by_int16#"
  end

  module Indexed_by_int32 : sig
    external get_int8
      :  (bigstring[@local_opt])
      -> int32_u
      -> int8#
      = "%caml_bigstring_geti8#_indexed_by_int32#"

    external set_int8
      :  (bigstring[@local_opt])
      -> int32_u
      -> int8#
      -> unit
      = "%caml_bigstring_set8#_indexed_by_int32#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> int32_u
      -> int8#
      = "%caml_bigstring_geti8u#_indexed_by_int32#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> int32_u
      -> int8#
      -> unit
      = "%caml_bigstring_set8u#_indexed_by_int32#"

    external get_int16
      :  (bigstring[@local_opt])
      -> int32_u
      -> int16#
      = "%caml_bigstring_geti16#_indexed_by_int32#"

    external set_int16
      :  (bigstring[@local_opt])
      -> int32_u
      -> int16#
      -> unit
      = "%caml_bigstring_set16#_indexed_by_int32#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> int32_u
      -> int16#
      = "%caml_bigstring_geti16u#_indexed_by_int32#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> int32_u
      -> int16#
      -> unit
      = "%caml_bigstring_set16u#_indexed_by_int32#"

    val get_int16_le : bigstring @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val get_int16_be : bigstring @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val set_int16_le : bigstring @ local -> pos:int32_u -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bigstring @ local -> pos:int32_u -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bigstring @ local -> pos:int32_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bigstring @ local -> pos:int32_u -> int16# [@@zero_alloc]

    val unsafe_set_int16_le : bigstring @ local -> pos:int32_u -> int16# -> unit
    [@@zero_alloc]

    val unsafe_set_int16_be : bigstring @ local -> pos:int32_u -> int16# -> unit
    [@@zero_alloc]

    external get_int32
      :  (bigstring[@local_opt])
      -> int32_u
      -> int32_u
      = "%caml_bigstring_get32#_indexed_by_int32#"

    external set_int32
      :  (bigstring[@local_opt])
      -> int32_u
      -> int32_u
      -> unit
      = "%caml_bigstring_set32#_indexed_by_int32#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> int32_u
      -> int32_u
      = "%caml_bigstring_get32u#_indexed_by_int32#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> int32_u
      -> int32_u
      -> unit
      = "%caml_bigstring_set32u#_indexed_by_int32#"

    val get_int32_le : bigstring @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val get_int32_be : bigstring @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val set_int32_le : bigstring @ local -> pos:int32_u -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bigstring @ local -> pos:int32_u -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bigstring @ local -> pos:int32_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bigstring @ local -> pos:int32_u -> int32_u [@@zero_alloc]

    val unsafe_set_int32_le : bigstring @ local -> pos:int32_u -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bigstring @ local -> pos:int32_u -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bigstring[@local_opt])
      -> int32_u
      -> int64_u
      = "%caml_bigstring_get64#_indexed_by_int32#"

    external set_int64
      :  (bigstring[@local_opt])
      -> int32_u
      -> int64_u
      -> unit
      = "%caml_bigstring_set64#_indexed_by_int32#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> int32_u
      -> int64_u
      = "%caml_bigstring_get64u#_indexed_by_int32#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> int32_u
      -> int64_u
      -> unit
      = "%caml_bigstring_set64u#_indexed_by_int32#"

    val get_int64_le : bigstring @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val get_int64_be : bigstring @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val set_int64_le : bigstring @ local -> pos:int32_u -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bigstring @ local -> pos:int32_u -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bigstring @ local -> pos:int32_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bigstring @ local -> pos:int32_u -> int64_u [@@zero_alloc]

    val unsafe_set_int64_le : bigstring @ local -> pos:int32_u -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bigstring @ local -> pos:int32_u -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bigstring[@local_opt])
      -> int32_u
      -> float32_u
      = "%caml_bigstring_getf32#_indexed_by_int32#"

    external set_float32
      :  (bigstring[@local_opt])
      -> int32_u
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32#_indexed_by_int32#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> int32_u
      -> float32_u
      = "%caml_bigstring_getf32u#_indexed_by_int32#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> int32_u
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32u#_indexed_by_int32#"
  end

  module Indexed_by_int64 : sig
    external get_int8
      :  (bigstring[@local_opt])
      -> int64_u
      -> int8#
      = "%caml_bigstring_geti8#_indexed_by_int64#"

    external set_int8
      :  (bigstring[@local_opt])
      -> int64_u
      -> int8#
      -> unit
      = "%caml_bigstring_set8#_indexed_by_int64#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> int64_u
      -> int8#
      = "%caml_bigstring_geti8u#_indexed_by_int64#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> int64_u
      -> int8#
      -> unit
      = "%caml_bigstring_set8u#_indexed_by_int64#"

    external get_int16
      :  (bigstring[@local_opt])
      -> int64_u
      -> int16#
      = "%caml_bigstring_geti16#_indexed_by_int64#"

    external set_int16
      :  (bigstring[@local_opt])
      -> int64_u
      -> int16#
      -> unit
      = "%caml_bigstring_set16#_indexed_by_int64#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> int64_u
      -> int16#
      = "%caml_bigstring_geti16u#_indexed_by_int64#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> int64_u
      -> int16#
      -> unit
      = "%caml_bigstring_set16u#_indexed_by_int64#"

    val get_int16_le : bigstring @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val get_int16_be : bigstring @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val set_int16_le : bigstring @ local -> pos:int64_u -> int16# -> unit [@@zero_alloc]
    val set_int16_be : bigstring @ local -> pos:int64_u -> int16# -> unit [@@zero_alloc]
    val unsafe_get_int16_le : bigstring @ local -> pos:int64_u -> int16# [@@zero_alloc]
    val unsafe_get_int16_be : bigstring @ local -> pos:int64_u -> int16# [@@zero_alloc]

    val unsafe_set_int16_le : bigstring @ local -> pos:int64_u -> int16# -> unit
    [@@zero_alloc]

    val unsafe_set_int16_be : bigstring @ local -> pos:int64_u -> int16# -> unit
    [@@zero_alloc]

    external get_int32
      :  (bigstring[@local_opt])
      -> int64_u
      -> int32_u
      = "%caml_bigstring_get32#_indexed_by_int64#"

    external set_int32
      :  (bigstring[@local_opt])
      -> int64_u
      -> int32_u
      -> unit
      = "%caml_bigstring_set32#_indexed_by_int64#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> int64_u
      -> int32_u
      = "%caml_bigstring_get32u#_indexed_by_int64#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> int64_u
      -> int32_u
      -> unit
      = "%caml_bigstring_set32u#_indexed_by_int64#"

    val get_int32_le : bigstring @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val get_int32_be : bigstring @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val set_int32_le : bigstring @ local -> pos:int64_u -> int32_u -> unit [@@zero_alloc]
    val set_int32_be : bigstring @ local -> pos:int64_u -> int32_u -> unit [@@zero_alloc]
    val unsafe_get_int32_le : bigstring @ local -> pos:int64_u -> int32_u [@@zero_alloc]
    val unsafe_get_int32_be : bigstring @ local -> pos:int64_u -> int32_u [@@zero_alloc]

    val unsafe_set_int32_le : bigstring @ local -> pos:int64_u -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bigstring @ local -> pos:int64_u -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bigstring[@local_opt])
      -> int64_u
      -> int64_u
      = "%caml_bigstring_get64#_indexed_by_int64#"

    external set_int64
      :  (bigstring[@local_opt])
      -> int64_u
      -> int64_u
      -> unit
      = "%caml_bigstring_set64#_indexed_by_int64#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> int64_u
      -> int64_u
      = "%caml_bigstring_get64u#_indexed_by_int64#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> int64_u
      -> int64_u
      -> unit
      = "%caml_bigstring_set64u#_indexed_by_int64#"

    val get_int64_le : bigstring @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val get_int64_be : bigstring @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val set_int64_le : bigstring @ local -> pos:int64_u -> int64_u -> unit [@@zero_alloc]
    val set_int64_be : bigstring @ local -> pos:int64_u -> int64_u -> unit [@@zero_alloc]
    val unsafe_get_int64_le : bigstring @ local -> pos:int64_u -> int64_u [@@zero_alloc]
    val unsafe_get_int64_be : bigstring @ local -> pos:int64_u -> int64_u [@@zero_alloc]

    val unsafe_set_int64_le : bigstring @ local -> pos:int64_u -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bigstring @ local -> pos:int64_u -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bigstring[@local_opt])
      -> int64_u
      -> float32_u
      = "%caml_bigstring_getf32#_indexed_by_int64#"

    external set_float32
      :  (bigstring[@local_opt])
      -> int64_u
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32#_indexed_by_int64#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> int64_u
      -> float32_u
      = "%caml_bigstring_getf32u#_indexed_by_int64#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> int64_u
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32u#_indexed_by_int64#"
  end

  module Indexed_by_nativeint : sig
    external get_int8
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int8#
      = "%caml_bigstring_geti8#_indexed_by_nativeint#"

    external set_int8
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int8#
      -> unit
      = "%caml_bigstring_set8#_indexed_by_nativeint#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int8#
      = "%caml_bigstring_geti8u#_indexed_by_nativeint#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int8#
      -> unit
      = "%caml_bigstring_set8u#_indexed_by_nativeint#"

    external get_int16
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int16#
      = "%caml_bigstring_geti16#_indexed_by_nativeint#"

    external set_int16
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int16#
      -> unit
      = "%caml_bigstring_set16#_indexed_by_nativeint#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int16#
      = "%caml_bigstring_geti16u#_indexed_by_nativeint#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int16#
      -> unit
      = "%caml_bigstring_set16u#_indexed_by_nativeint#"

    val get_int16_le : bigstring @ local -> pos:nativeint_u -> int16# [@@zero_alloc]
    val get_int16_be : bigstring @ local -> pos:nativeint_u -> int16# [@@zero_alloc]

    val set_int16_le : bigstring @ local -> pos:nativeint_u -> int16# -> unit
    [@@zero_alloc]

    val set_int16_be : bigstring @ local -> pos:nativeint_u -> int16# -> unit
    [@@zero_alloc]

    val unsafe_get_int16_le : bigstring @ local -> pos:nativeint_u -> int16#
    [@@zero_alloc]

    val unsafe_get_int16_be : bigstring @ local -> pos:nativeint_u -> int16#
    [@@zero_alloc]

    val unsafe_set_int16_le : bigstring @ local -> pos:nativeint_u -> int16# -> unit
    [@@zero_alloc]

    val unsafe_set_int16_be : bigstring @ local -> pos:nativeint_u -> int16# -> unit
    [@@zero_alloc]

    external get_int32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int32_u
      = "%caml_bigstring_get32#_indexed_by_nativeint#"

    external set_int32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int32_u
      -> unit
      = "%caml_bigstring_set32#_indexed_by_nativeint#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int32_u
      = "%caml_bigstring_get32u#_indexed_by_nativeint#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int32_u
      -> unit
      = "%caml_bigstring_set32u#_indexed_by_nativeint#"

    val get_int32_le : bigstring @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]
    val get_int32_be : bigstring @ local -> pos:nativeint_u -> int32_u [@@zero_alloc]

    val set_int32_le : bigstring @ local -> pos:nativeint_u -> int32_u -> unit
    [@@zero_alloc]

    val set_int32_be : bigstring @ local -> pos:nativeint_u -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_get_int32_le : bigstring @ local -> pos:nativeint_u -> int32_u
    [@@zero_alloc]

    val unsafe_get_int32_be : bigstring @ local -> pos:nativeint_u -> int32_u
    [@@zero_alloc]

    val unsafe_set_int32_le : bigstring @ local -> pos:nativeint_u -> int32_u -> unit
    [@@zero_alloc]

    val unsafe_set_int32_be : bigstring @ local -> pos:nativeint_u -> int32_u -> unit
    [@@zero_alloc]

    external get_int64
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int64_u
      = "%caml_bigstring_get64#_indexed_by_nativeint#"

    external set_int64
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int64_u
      -> unit
      = "%caml_bigstring_set64#_indexed_by_nativeint#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int64_u
      = "%caml_bigstring_get64u#_indexed_by_nativeint#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int64_u
      -> unit
      = "%caml_bigstring_set64u#_indexed_by_nativeint#"

    val get_int64_le : bigstring @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]
    val get_int64_be : bigstring @ local -> pos:nativeint_u -> int64_u [@@zero_alloc]

    val set_int64_le : bigstring @ local -> pos:nativeint_u -> int64_u -> unit
    [@@zero_alloc]

    val set_int64_be : bigstring @ local -> pos:nativeint_u -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_get_int64_le : bigstring @ local -> pos:nativeint_u -> int64_u
    [@@zero_alloc]

    val unsafe_get_int64_be : bigstring @ local -> pos:nativeint_u -> int64_u
    [@@zero_alloc]

    val unsafe_set_int64_le : bigstring @ local -> pos:nativeint_u -> int64_u -> unit
    [@@zero_alloc]

    val unsafe_set_int64_be : bigstring @ local -> pos:nativeint_u -> int64_u -> unit
    [@@zero_alloc]

    external get_float32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> float32_u
      = "%caml_bigstring_getf32#_indexed_by_nativeint#"

    external set_float32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32#_indexed_by_nativeint#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> float32_u
      = "%caml_bigstring_getf32u#_indexed_by_nativeint#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> float32_u
      -> unit
      = "%caml_bigstring_setf32u#_indexed_by_nativeint#"
  end
end
(*$*)
