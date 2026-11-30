open! Base
module Bigarray = Stdlib.Bigarray

type bigstring = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

external swap16 : int16# -> int16# @@ portable = "%int16#_bswap"
external swap32 : int32_u -> int32_u @@ portable = "%int32#_bswap"
external swap64 : int64_u -> int64_u @@ portable = "%int64#_bswap"

(*$ Unboxed_indexing_cinaps.Stringlike.generate Impl *)
module Bytes = struct
  external get_int8
    :  (bytes[@local_opt])
    -> int
    -> int8#
    @@ portable
    = "%caml_bytes_geti8#"

  external set_int8
    :  (bytes[@local_opt])
    -> int
    -> int8#
    -> unit
    @@ portable
    = "%caml_bytes_set8#"

  external unsafe_get_int8
    :  (bytes[@local_opt])
    -> int
    -> int8#
    @@ portable
    = "%caml_bytes_geti8u#"

  external unsafe_set_int8
    :  (bytes[@local_opt])
    -> int
    -> int8#
    -> unit
    @@ portable
    = "%caml_bytes_set8u#"

  external get_int16
    :  (bytes[@local_opt])
    -> int
    -> int16#
    @@ portable
    = "%caml_bytes_geti16#"

  external set_int16
    :  (bytes[@local_opt])
    -> int
    -> int16#
    -> unit
    @@ portable
    = "%caml_bytes_set16#"

  external unsafe_get_int16
    :  (bytes[@local_opt])
    -> int
    -> int16#
    @@ portable
    = "%caml_bytes_geti16u#"

  external unsafe_set_int16
    :  (bytes[@local_opt])
    -> int
    -> int16#
    -> unit
    @@ portable
    = "%caml_bytes_set16u#"

  let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
  let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
  let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

  let[@inline always] [@zero_alloc] get_int16_le t ~pos =
    (get_int16_le [@inlined always]) t ~pos
  ;;

  let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

  let[@inline always] [@zero_alloc] get_int16_be t ~pos =
    (get_int16_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
  let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
  let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

  let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
    (set_int16_le [@inlined always]) t ~pos x
  ;;

  let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

  let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
    (set_int16_be [@inlined always]) t ~pos x
  ;;

  let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
  let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

  let unsafe_get_int16_le =
    if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
    (unsafe_get_int16_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int16_be =
    if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
    (unsafe_get_int16_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
  let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

  let unsafe_set_int16_le =
    if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
    (unsafe_set_int16_le [@inlined always]) t ~pos x
  ;;

  let unsafe_set_int16_be =
    if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
    (unsafe_set_int16_be [@inlined always]) t ~pos x
  ;;

  external get_int32
    :  (bytes[@local_opt])
    -> int
    -> int32_u
    @@ portable
    = "%caml_bytes_get32#"

  external set_int32
    :  (bytes[@local_opt])
    -> int
    -> int32_u
    -> unit
    @@ portable
    = "%caml_bytes_set32#"

  external unsafe_get_int32
    :  (bytes[@local_opt])
    -> int
    -> int32_u
    @@ portable
    = "%caml_bytes_get32u#"

  external unsafe_set_int32
    :  (bytes[@local_opt])
    -> int
    -> int32_u
    -> unit
    @@ portable
    = "%caml_bytes_set32u#"

  let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
  let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
  let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

  let[@inline always] [@zero_alloc] get_int32_le t ~pos =
    (get_int32_le [@inlined always]) t ~pos
  ;;

  let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

  let[@inline always] [@zero_alloc] get_int32_be t ~pos =
    (get_int32_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
  let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
  let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

  let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
    (set_int32_le [@inlined always]) t ~pos x
  ;;

  let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

  let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
    (set_int32_be [@inlined always]) t ~pos x
  ;;

  let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
  let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

  let unsafe_get_int32_le =
    if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
    (unsafe_get_int32_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int32_be =
    if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
    (unsafe_get_int32_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
  let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

  let unsafe_set_int32_le =
    if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
    (unsafe_set_int32_le [@inlined always]) t ~pos x
  ;;

  let unsafe_set_int32_be =
    if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
    (unsafe_set_int32_be [@inlined always]) t ~pos x
  ;;

  external get_int64
    :  (bytes[@local_opt])
    -> int
    -> int64_u
    @@ portable
    = "%caml_bytes_get64#"

  external set_int64
    :  (bytes[@local_opt])
    -> int
    -> int64_u
    -> unit
    @@ portable
    = "%caml_bytes_set64#"

  external unsafe_get_int64
    :  (bytes[@local_opt])
    -> int
    -> int64_u
    @@ portable
    = "%caml_bytes_get64u#"

  external unsafe_set_int64
    :  (bytes[@local_opt])
    -> int
    -> int64_u
    -> unit
    @@ portable
    = "%caml_bytes_set64u#"

  let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
  let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
  let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

  let[@inline always] [@zero_alloc] get_int64_le t ~pos =
    (get_int64_le [@inlined always]) t ~pos
  ;;

  let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

  let[@inline always] [@zero_alloc] get_int64_be t ~pos =
    (get_int64_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
  let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
  let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

  let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
    (set_int64_le [@inlined always]) t ~pos x
  ;;

  let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

  let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
    (set_int64_be [@inlined always]) t ~pos x
  ;;

  let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
  let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

  let unsafe_get_int64_le =
    if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
    (unsafe_get_int64_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int64_be =
    if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
    (unsafe_get_int64_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
  let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

  let unsafe_set_int64_le =
    if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
    (unsafe_set_int64_le [@inlined always]) t ~pos x
  ;;

  let unsafe_set_int64_be =
    if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
    (unsafe_set_int64_be [@inlined always]) t ~pos x
  ;;

  external get_float32
    :  (bytes[@local_opt])
    -> int
    -> float32_u
    @@ portable
    = "%caml_bytes_getf32#"

  external set_float32
    :  (bytes[@local_opt])
    -> int
    -> float32_u
    -> unit
    @@ portable
    = "%caml_bytes_setf32#"

  external unsafe_get_float32
    :  (bytes[@local_opt])
    -> int
    -> float32_u
    @@ portable
    = "%caml_bytes_getf32u#"

  external unsafe_set_float32
    :  (bytes[@local_opt])
    -> int
    -> float32_u
    -> unit
    @@ portable
    = "%caml_bytes_setf32u#"

  module Indexed_by_int8 = struct
    external get_int8
      :  (bytes[@local_opt])
      -> int8#
      -> int8#
      @@ portable
      = "%caml_bytes_geti8#_indexed_by_int8#"

    external set_int8
      :  (bytes[@local_opt])
      -> int8#
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8#_indexed_by_int8#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> int8#
      -> int8#
      @@ portable
      = "%caml_bytes_geti8u#_indexed_by_int8#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> int8#
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8u#_indexed_by_int8#"

    external get_int16
      :  (bytes[@local_opt])
      -> int8#
      -> int16#
      @@ portable
      = "%caml_bytes_geti16#_indexed_by_int8#"

    external set_int16
      :  (bytes[@local_opt])
      -> int8#
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16#_indexed_by_int8#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> int8#
      -> int16#
      @@ portable
      = "%caml_bytes_geti16u#_indexed_by_int8#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> int8#
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16u#_indexed_by_int8#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bytes[@local_opt])
      -> int8#
      -> int32_u
      @@ portable
      = "%caml_bytes_get32#_indexed_by_int8#"

    external set_int32
      :  (bytes[@local_opt])
      -> int8#
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32#_indexed_by_int8#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> int8#
      -> int32_u
      @@ portable
      = "%caml_bytes_get32u#_indexed_by_int8#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> int8#
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32u#_indexed_by_int8#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bytes[@local_opt])
      -> int8#
      -> int64_u
      @@ portable
      = "%caml_bytes_get64#_indexed_by_int8#"

    external set_int64
      :  (bytes[@local_opt])
      -> int8#
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64#_indexed_by_int8#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> int8#
      -> int64_u
      @@ portable
      = "%caml_bytes_get64u#_indexed_by_int8#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> int8#
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64u#_indexed_by_int8#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bytes[@local_opt])
      -> int8#
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32#_indexed_by_int8#"

    external set_float32
      :  (bytes[@local_opt])
      -> int8#
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32#_indexed_by_int8#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> int8#
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32u#_indexed_by_int8#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> int8#
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32u#_indexed_by_int8#"
  end

  module Indexed_by_int16 = struct
    external get_int8
      :  (bytes[@local_opt])
      -> int16#
      -> int8#
      @@ portable
      = "%caml_bytes_geti8#_indexed_by_int16#"

    external set_int8
      :  (bytes[@local_opt])
      -> int16#
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8#_indexed_by_int16#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> int16#
      -> int8#
      @@ portable
      = "%caml_bytes_geti8u#_indexed_by_int16#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> int16#
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8u#_indexed_by_int16#"

    external get_int16
      :  (bytes[@local_opt])
      -> int16#
      -> int16#
      @@ portable
      = "%caml_bytes_geti16#_indexed_by_int16#"

    external set_int16
      :  (bytes[@local_opt])
      -> int16#
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16#_indexed_by_int16#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> int16#
      -> int16#
      @@ portable
      = "%caml_bytes_geti16u#_indexed_by_int16#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> int16#
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16u#_indexed_by_int16#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bytes[@local_opt])
      -> int16#
      -> int32_u
      @@ portable
      = "%caml_bytes_get32#_indexed_by_int16#"

    external set_int32
      :  (bytes[@local_opt])
      -> int16#
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32#_indexed_by_int16#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> int16#
      -> int32_u
      @@ portable
      = "%caml_bytes_get32u#_indexed_by_int16#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> int16#
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32u#_indexed_by_int16#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bytes[@local_opt])
      -> int16#
      -> int64_u
      @@ portable
      = "%caml_bytes_get64#_indexed_by_int16#"

    external set_int64
      :  (bytes[@local_opt])
      -> int16#
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64#_indexed_by_int16#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> int16#
      -> int64_u
      @@ portable
      = "%caml_bytes_get64u#_indexed_by_int16#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> int16#
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64u#_indexed_by_int16#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bytes[@local_opt])
      -> int16#
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32#_indexed_by_int16#"

    external set_float32
      :  (bytes[@local_opt])
      -> int16#
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32#_indexed_by_int16#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> int16#
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32u#_indexed_by_int16#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> int16#
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32u#_indexed_by_int16#"
  end

  module Indexed_by_int32 = struct
    external get_int8
      :  (bytes[@local_opt])
      -> int32_u
      -> int8#
      @@ portable
      = "%caml_bytes_geti8#_indexed_by_int32#"

    external set_int8
      :  (bytes[@local_opt])
      -> int32_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8#_indexed_by_int32#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> int32_u
      -> int8#
      @@ portable
      = "%caml_bytes_geti8u#_indexed_by_int32#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> int32_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8u#_indexed_by_int32#"

    external get_int16
      :  (bytes[@local_opt])
      -> int32_u
      -> int16#
      @@ portable
      = "%caml_bytes_geti16#_indexed_by_int32#"

    external set_int16
      :  (bytes[@local_opt])
      -> int32_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16#_indexed_by_int32#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> int32_u
      -> int16#
      @@ portable
      = "%caml_bytes_geti16u#_indexed_by_int32#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> int32_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16u#_indexed_by_int32#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bytes[@local_opt])
      -> int32_u
      -> int32_u
      @@ portable
      = "%caml_bytes_get32#_indexed_by_int32#"

    external set_int32
      :  (bytes[@local_opt])
      -> int32_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32#_indexed_by_int32#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> int32_u
      -> int32_u
      @@ portable
      = "%caml_bytes_get32u#_indexed_by_int32#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> int32_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32u#_indexed_by_int32#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bytes[@local_opt])
      -> int32_u
      -> int64_u
      @@ portable
      = "%caml_bytes_get64#_indexed_by_int32#"

    external set_int64
      :  (bytes[@local_opt])
      -> int32_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64#_indexed_by_int32#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> int32_u
      -> int64_u
      @@ portable
      = "%caml_bytes_get64u#_indexed_by_int32#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> int32_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64u#_indexed_by_int32#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bytes[@local_opt])
      -> int32_u
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32#_indexed_by_int32#"

    external set_float32
      :  (bytes[@local_opt])
      -> int32_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32#_indexed_by_int32#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> int32_u
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32u#_indexed_by_int32#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> int32_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32u#_indexed_by_int32#"
  end

  module Indexed_by_int64 = struct
    external get_int8
      :  (bytes[@local_opt])
      -> int64_u
      -> int8#
      @@ portable
      = "%caml_bytes_geti8#_indexed_by_int64#"

    external set_int8
      :  (bytes[@local_opt])
      -> int64_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8#_indexed_by_int64#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> int64_u
      -> int8#
      @@ portable
      = "%caml_bytes_geti8u#_indexed_by_int64#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> int64_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8u#_indexed_by_int64#"

    external get_int16
      :  (bytes[@local_opt])
      -> int64_u
      -> int16#
      @@ portable
      = "%caml_bytes_geti16#_indexed_by_int64#"

    external set_int16
      :  (bytes[@local_opt])
      -> int64_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16#_indexed_by_int64#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> int64_u
      -> int16#
      @@ portable
      = "%caml_bytes_geti16u#_indexed_by_int64#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> int64_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16u#_indexed_by_int64#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bytes[@local_opt])
      -> int64_u
      -> int32_u
      @@ portable
      = "%caml_bytes_get32#_indexed_by_int64#"

    external set_int32
      :  (bytes[@local_opt])
      -> int64_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32#_indexed_by_int64#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> int64_u
      -> int32_u
      @@ portable
      = "%caml_bytes_get32u#_indexed_by_int64#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> int64_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32u#_indexed_by_int64#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bytes[@local_opt])
      -> int64_u
      -> int64_u
      @@ portable
      = "%caml_bytes_get64#_indexed_by_int64#"

    external set_int64
      :  (bytes[@local_opt])
      -> int64_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64#_indexed_by_int64#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> int64_u
      -> int64_u
      @@ portable
      = "%caml_bytes_get64u#_indexed_by_int64#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> int64_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64u#_indexed_by_int64#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bytes[@local_opt])
      -> int64_u
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32#_indexed_by_int64#"

    external set_float32
      :  (bytes[@local_opt])
      -> int64_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32#_indexed_by_int64#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> int64_u
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32u#_indexed_by_int64#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> int64_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32u#_indexed_by_int64#"
  end

  module Indexed_by_nativeint = struct
    external get_int8
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int8#
      @@ portable
      = "%caml_bytes_geti8#_indexed_by_nativeint#"

    external set_int8
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8#_indexed_by_nativeint#"

    external unsafe_get_int8
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int8#
      @@ portable
      = "%caml_bytes_geti8u#_indexed_by_nativeint#"

    external unsafe_set_int8
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bytes_set8u#_indexed_by_nativeint#"

    external get_int16
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int16#
      @@ portable
      = "%caml_bytes_geti16#_indexed_by_nativeint#"

    external set_int16
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16#_indexed_by_nativeint#"

    external unsafe_get_int16
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int16#
      @@ portable
      = "%caml_bytes_geti16u#_indexed_by_nativeint#"

    external unsafe_set_int16
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bytes_set16u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int32_u
      @@ portable
      = "%caml_bytes_get32#_indexed_by_nativeint#"

    external set_int32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32#_indexed_by_nativeint#"

    external unsafe_get_int32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int32_u
      @@ portable
      = "%caml_bytes_get32u#_indexed_by_nativeint#"

    external unsafe_set_int32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bytes_set32u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int64_u
      @@ portable
      = "%caml_bytes_get64#_indexed_by_nativeint#"

    external set_int64
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64#_indexed_by_nativeint#"

    external unsafe_get_int64
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int64_u
      @@ portable
      = "%caml_bytes_get64u#_indexed_by_nativeint#"

    external unsafe_set_int64
      :  (bytes[@local_opt])
      -> nativeint_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bytes_set64u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32#_indexed_by_nativeint#"

    external set_float32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32#_indexed_by_nativeint#"

    external unsafe_get_float32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> float32_u
      @@ portable
      = "%caml_bytes_getf32u#_indexed_by_nativeint#"

    external unsafe_set_float32
      :  (bytes[@local_opt])
      -> nativeint_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bytes_setf32u#_indexed_by_nativeint#"
  end
end

module String = struct
  external get_int8
    :  (string[@local_opt])
    -> int
    -> int8#
    @@ portable
    = "%caml_string_geti8#"

  external unsafe_get_int8
    :  (string[@local_opt])
    -> int
    -> int8#
    @@ portable
    = "%caml_string_geti8u#"

  external get_int16
    :  (string[@local_opt])
    -> int
    -> int16#
    @@ portable
    = "%caml_string_geti16#"

  external unsafe_get_int16
    :  (string[@local_opt])
    -> int
    -> int16#
    @@ portable
    = "%caml_string_geti16u#"

  let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
  let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
  let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

  let[@inline always] [@zero_alloc] get_int16_le t ~pos =
    (get_int16_le [@inlined always]) t ~pos
  ;;

  let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

  let[@inline always] [@zero_alloc] get_int16_be t ~pos =
    (get_int16_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
  let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

  let unsafe_get_int16_le =
    if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
    (unsafe_get_int16_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int16_be =
    if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
    (unsafe_get_int16_be [@inlined always]) t ~pos
  ;;

  external get_int32
    :  (string[@local_opt])
    -> int
    -> int32_u
    @@ portable
    = "%caml_string_get32#"

  external unsafe_get_int32
    :  (string[@local_opt])
    -> int
    -> int32_u
    @@ portable
    = "%caml_string_get32u#"

  let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
  let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
  let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

  let[@inline always] [@zero_alloc] get_int32_le t ~pos =
    (get_int32_le [@inlined always]) t ~pos
  ;;

  let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

  let[@inline always] [@zero_alloc] get_int32_be t ~pos =
    (get_int32_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
  let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

  let unsafe_get_int32_le =
    if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
    (unsafe_get_int32_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int32_be =
    if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
    (unsafe_get_int32_be [@inlined always]) t ~pos
  ;;

  external get_int64
    :  (string[@local_opt])
    -> int
    -> int64_u
    @@ portable
    = "%caml_string_get64#"

  external unsafe_get_int64
    :  (string[@local_opt])
    -> int
    -> int64_u
    @@ portable
    = "%caml_string_get64u#"

  let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
  let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
  let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

  let[@inline always] [@zero_alloc] get_int64_le t ~pos =
    (get_int64_le [@inlined always]) t ~pos
  ;;

  let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

  let[@inline always] [@zero_alloc] get_int64_be t ~pos =
    (get_int64_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
  let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

  let unsafe_get_int64_le =
    if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
    (unsafe_get_int64_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int64_be =
    if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
    (unsafe_get_int64_be [@inlined always]) t ~pos
  ;;

  external get_float32
    :  (string[@local_opt])
    -> int
    -> float32_u
    @@ portable
    = "%caml_string_getf32#"

  external unsafe_get_float32
    :  (string[@local_opt])
    -> int
    -> float32_u
    @@ portable
    = "%caml_string_getf32u#"

  module Indexed_by_int8 = struct
    external get_int8
      :  (string[@local_opt])
      -> int8#
      -> int8#
      @@ portable
      = "%caml_string_geti8#_indexed_by_int8#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> int8#
      -> int8#
      @@ portable
      = "%caml_string_geti8u#_indexed_by_int8#"

    external get_int16
      :  (string[@local_opt])
      -> int8#
      -> int16#
      @@ portable
      = "%caml_string_geti16#_indexed_by_int8#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> int8#
      -> int16#
      @@ portable
      = "%caml_string_geti16u#_indexed_by_int8#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    external get_int32
      :  (string[@local_opt])
      -> int8#
      -> int32_u
      @@ portable
      = "%caml_string_get32#_indexed_by_int8#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> int8#
      -> int32_u
      @@ portable
      = "%caml_string_get32u#_indexed_by_int8#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    external get_int64
      :  (string[@local_opt])
      -> int8#
      -> int64_u
      @@ portable
      = "%caml_string_get64#_indexed_by_int8#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> int8#
      -> int64_u
      @@ portable
      = "%caml_string_get64u#_indexed_by_int8#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    external get_float32
      :  (string[@local_opt])
      -> int8#
      -> float32_u
      @@ portable
      = "%caml_string_getf32#_indexed_by_int8#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> int8#
      -> float32_u
      @@ portable
      = "%caml_string_getf32u#_indexed_by_int8#"
  end

  module Indexed_by_int16 = struct
    external get_int8
      :  (string[@local_opt])
      -> int16#
      -> int8#
      @@ portable
      = "%caml_string_geti8#_indexed_by_int16#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> int16#
      -> int8#
      @@ portable
      = "%caml_string_geti8u#_indexed_by_int16#"

    external get_int16
      :  (string[@local_opt])
      -> int16#
      -> int16#
      @@ portable
      = "%caml_string_geti16#_indexed_by_int16#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> int16#
      -> int16#
      @@ portable
      = "%caml_string_geti16u#_indexed_by_int16#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    external get_int32
      :  (string[@local_opt])
      -> int16#
      -> int32_u
      @@ portable
      = "%caml_string_get32#_indexed_by_int16#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> int16#
      -> int32_u
      @@ portable
      = "%caml_string_get32u#_indexed_by_int16#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    external get_int64
      :  (string[@local_opt])
      -> int16#
      -> int64_u
      @@ portable
      = "%caml_string_get64#_indexed_by_int16#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> int16#
      -> int64_u
      @@ portable
      = "%caml_string_get64u#_indexed_by_int16#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    external get_float32
      :  (string[@local_opt])
      -> int16#
      -> float32_u
      @@ portable
      = "%caml_string_getf32#_indexed_by_int16#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> int16#
      -> float32_u
      @@ portable
      = "%caml_string_getf32u#_indexed_by_int16#"
  end

  module Indexed_by_int32 = struct
    external get_int8
      :  (string[@local_opt])
      -> int32_u
      -> int8#
      @@ portable
      = "%caml_string_geti8#_indexed_by_int32#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> int32_u
      -> int8#
      @@ portable
      = "%caml_string_geti8u#_indexed_by_int32#"

    external get_int16
      :  (string[@local_opt])
      -> int32_u
      -> int16#
      @@ portable
      = "%caml_string_geti16#_indexed_by_int32#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> int32_u
      -> int16#
      @@ portable
      = "%caml_string_geti16u#_indexed_by_int32#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    external get_int32
      :  (string[@local_opt])
      -> int32_u
      -> int32_u
      @@ portable
      = "%caml_string_get32#_indexed_by_int32#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> int32_u
      -> int32_u
      @@ portable
      = "%caml_string_get32u#_indexed_by_int32#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    external get_int64
      :  (string[@local_opt])
      -> int32_u
      -> int64_u
      @@ portable
      = "%caml_string_get64#_indexed_by_int32#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> int32_u
      -> int64_u
      @@ portable
      = "%caml_string_get64u#_indexed_by_int32#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    external get_float32
      :  (string[@local_opt])
      -> int32_u
      -> float32_u
      @@ portable
      = "%caml_string_getf32#_indexed_by_int32#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> int32_u
      -> float32_u
      @@ portable
      = "%caml_string_getf32u#_indexed_by_int32#"
  end

  module Indexed_by_int64 = struct
    external get_int8
      :  (string[@local_opt])
      -> int64_u
      -> int8#
      @@ portable
      = "%caml_string_geti8#_indexed_by_int64#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> int64_u
      -> int8#
      @@ portable
      = "%caml_string_geti8u#_indexed_by_int64#"

    external get_int16
      :  (string[@local_opt])
      -> int64_u
      -> int16#
      @@ portable
      = "%caml_string_geti16#_indexed_by_int64#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> int64_u
      -> int16#
      @@ portable
      = "%caml_string_geti16u#_indexed_by_int64#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    external get_int32
      :  (string[@local_opt])
      -> int64_u
      -> int32_u
      @@ portable
      = "%caml_string_get32#_indexed_by_int64#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> int64_u
      -> int32_u
      @@ portable
      = "%caml_string_get32u#_indexed_by_int64#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    external get_int64
      :  (string[@local_opt])
      -> int64_u
      -> int64_u
      @@ portable
      = "%caml_string_get64#_indexed_by_int64#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> int64_u
      -> int64_u
      @@ portable
      = "%caml_string_get64u#_indexed_by_int64#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    external get_float32
      :  (string[@local_opt])
      -> int64_u
      -> float32_u
      @@ portable
      = "%caml_string_getf32#_indexed_by_int64#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> int64_u
      -> float32_u
      @@ portable
      = "%caml_string_getf32u#_indexed_by_int64#"
  end

  module Indexed_by_nativeint = struct
    external get_int8
      :  (string[@local_opt])
      -> nativeint_u
      -> int8#
      @@ portable
      = "%caml_string_geti8#_indexed_by_nativeint#"

    external unsafe_get_int8
      :  (string[@local_opt])
      -> nativeint_u
      -> int8#
      @@ portable
      = "%caml_string_geti8u#_indexed_by_nativeint#"

    external get_int16
      :  (string[@local_opt])
      -> nativeint_u
      -> int16#
      @@ portable
      = "%caml_string_geti16#_indexed_by_nativeint#"

    external unsafe_get_int16
      :  (string[@local_opt])
      -> nativeint_u
      -> int16#
      @@ portable
      = "%caml_string_geti16u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    external get_int32
      :  (string[@local_opt])
      -> nativeint_u
      -> int32_u
      @@ portable
      = "%caml_string_get32#_indexed_by_nativeint#"

    external unsafe_get_int32
      :  (string[@local_opt])
      -> nativeint_u
      -> int32_u
      @@ portable
      = "%caml_string_get32u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    external get_int64
      :  (string[@local_opt])
      -> nativeint_u
      -> int64_u
      @@ portable
      = "%caml_string_get64#_indexed_by_nativeint#"

    external unsafe_get_int64
      :  (string[@local_opt])
      -> nativeint_u
      -> int64_u
      @@ portable
      = "%caml_string_get64u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    external get_float32
      :  (string[@local_opt])
      -> nativeint_u
      -> float32_u
      @@ portable
      = "%caml_string_getf32#_indexed_by_nativeint#"

    external unsafe_get_float32
      :  (string[@local_opt])
      -> nativeint_u
      -> float32_u
      @@ portable
      = "%caml_string_getf32u#_indexed_by_nativeint#"
  end
end

module Bigstring = struct
  external get_int8
    :  (bigstring[@local_opt])
    -> int
    -> int8#
    @@ portable
    = "%caml_bigstring_geti8#"

  external set_int8
    :  (bigstring[@local_opt])
    -> int
    -> int8#
    -> unit
    @@ portable
    = "%caml_bigstring_set8#"

  external unsafe_get_int8
    :  (bigstring[@local_opt])
    -> int
    -> int8#
    @@ portable
    = "%caml_bigstring_geti8u#"

  external unsafe_set_int8
    :  (bigstring[@local_opt])
    -> int
    -> int8#
    -> unit
    @@ portable
    = "%caml_bigstring_set8u#"

  external get_int16
    :  (bigstring[@local_opt])
    -> int
    -> int16#
    @@ portable
    = "%caml_bigstring_geti16#"

  external set_int16
    :  (bigstring[@local_opt])
    -> int
    -> int16#
    -> unit
    @@ portable
    = "%caml_bigstring_set16#"

  external unsafe_get_int16
    :  (bigstring[@local_opt])
    -> int
    -> int16#
    @@ portable
    = "%caml_bigstring_geti16u#"

  external unsafe_set_int16
    :  (bigstring[@local_opt])
    -> int
    -> int16#
    -> unit
    @@ portable
    = "%caml_bigstring_set16u#"

  let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
  let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
  let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

  let[@inline always] [@zero_alloc] get_int16_le t ~pos =
    (get_int16_le [@inlined always]) t ~pos
  ;;

  let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

  let[@inline always] [@zero_alloc] get_int16_be t ~pos =
    (get_int16_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
  let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
  let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

  let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
    (set_int16_le [@inlined always]) t ~pos x
  ;;

  let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

  let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
    (set_int16_be [@inlined always]) t ~pos x
  ;;

  let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
  let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

  let unsafe_get_int16_le =
    if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
    (unsafe_get_int16_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int16_be =
    if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
    (unsafe_get_int16_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
  let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

  let unsafe_set_int16_le =
    if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
    (unsafe_set_int16_le [@inlined always]) t ~pos x
  ;;

  let unsafe_set_int16_be =
    if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
    (unsafe_set_int16_be [@inlined always]) t ~pos x
  ;;

  external get_int32
    :  (bigstring[@local_opt])
    -> int
    -> int32_u
    @@ portable
    = "%caml_bigstring_get32#"

  external set_int32
    :  (bigstring[@local_opt])
    -> int
    -> int32_u
    -> unit
    @@ portable
    = "%caml_bigstring_set32#"

  external unsafe_get_int32
    :  (bigstring[@local_opt])
    -> int
    -> int32_u
    @@ portable
    = "%caml_bigstring_get32u#"

  external unsafe_set_int32
    :  (bigstring[@local_opt])
    -> int
    -> int32_u
    -> unit
    @@ portable
    = "%caml_bigstring_set32u#"

  let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
  let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
  let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

  let[@inline always] [@zero_alloc] get_int32_le t ~pos =
    (get_int32_le [@inlined always]) t ~pos
  ;;

  let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

  let[@inline always] [@zero_alloc] get_int32_be t ~pos =
    (get_int32_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
  let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
  let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

  let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
    (set_int32_le [@inlined always]) t ~pos x
  ;;

  let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

  let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
    (set_int32_be [@inlined always]) t ~pos x
  ;;

  let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
  let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

  let unsafe_get_int32_le =
    if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
    (unsafe_get_int32_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int32_be =
    if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
    (unsafe_get_int32_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
  let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

  let unsafe_set_int32_le =
    if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
    (unsafe_set_int32_le [@inlined always]) t ~pos x
  ;;

  let unsafe_set_int32_be =
    if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
    (unsafe_set_int32_be [@inlined always]) t ~pos x
  ;;

  external get_int64
    :  (bigstring[@local_opt])
    -> int
    -> int64_u
    @@ portable
    = "%caml_bigstring_get64#"

  external set_int64
    :  (bigstring[@local_opt])
    -> int
    -> int64_u
    -> unit
    @@ portable
    = "%caml_bigstring_set64#"

  external unsafe_get_int64
    :  (bigstring[@local_opt])
    -> int
    -> int64_u
    @@ portable
    = "%caml_bigstring_get64u#"

  external unsafe_set_int64
    :  (bigstring[@local_opt])
    -> int
    -> int64_u
    -> unit
    @@ portable
    = "%caml_bigstring_set64u#"

  let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
  let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
  let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

  let[@inline always] [@zero_alloc] get_int64_le t ~pos =
    (get_int64_le [@inlined always]) t ~pos
  ;;

  let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

  let[@inline always] [@zero_alloc] get_int64_be t ~pos =
    (get_int64_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
  let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
  let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

  let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
    (set_int64_le [@inlined always]) t ~pos x
  ;;

  let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

  let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
    (set_int64_be [@inlined always]) t ~pos x
  ;;

  let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
  let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

  let unsafe_get_int64_le =
    if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
    (unsafe_get_int64_le [@inlined always]) t ~pos
  ;;

  let unsafe_get_int64_be =
    if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
    (unsafe_get_int64_be [@inlined always]) t ~pos
  ;;

  let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
  let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

  let unsafe_set_int64_le =
    if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
    (unsafe_set_int64_le [@inlined always]) t ~pos x
  ;;

  let unsafe_set_int64_be =
    if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
  ;;

  let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
    (unsafe_set_int64_be [@inlined always]) t ~pos x
  ;;

  external get_float32
    :  (bigstring[@local_opt])
    -> int
    -> float32_u
    @@ portable
    = "%caml_bigstring_getf32#"

  external set_float32
    :  (bigstring[@local_opt])
    -> int
    -> float32_u
    -> unit
    @@ portable
    = "%caml_bigstring_setf32#"

  external unsafe_get_float32
    :  (bigstring[@local_opt])
    -> int
    -> float32_u
    @@ portable
    = "%caml_bigstring_getf32u#"

  external unsafe_set_float32
    :  (bigstring[@local_opt])
    -> int
    -> float32_u
    -> unit
    @@ portable
    = "%caml_bigstring_setf32u#"

  module Indexed_by_int8 = struct
    external get_int8
      :  (bigstring[@local_opt])
      -> int8#
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8#_indexed_by_int8#"

    external set_int8
      :  (bigstring[@local_opt])
      -> int8#
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8#_indexed_by_int8#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> int8#
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8u#_indexed_by_int8#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> int8#
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8u#_indexed_by_int8#"

    external get_int16
      :  (bigstring[@local_opt])
      -> int8#
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16#_indexed_by_int8#"

    external set_int16
      :  (bigstring[@local_opt])
      -> int8#
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16#_indexed_by_int8#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> int8#
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16u#_indexed_by_int8#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> int8#
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16u#_indexed_by_int8#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bigstring[@local_opt])
      -> int8#
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32#_indexed_by_int8#"

    external set_int32
      :  (bigstring[@local_opt])
      -> int8#
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32#_indexed_by_int8#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> int8#
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32u#_indexed_by_int8#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> int8#
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32u#_indexed_by_int8#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bigstring[@local_opt])
      -> int8#
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64#_indexed_by_int8#"

    external set_int64
      :  (bigstring[@local_opt])
      -> int8#
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64#_indexed_by_int8#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> int8#
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64u#_indexed_by_int8#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> int8#
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64u#_indexed_by_int8#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bigstring[@local_opt])
      -> int8#
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32#_indexed_by_int8#"

    external set_float32
      :  (bigstring[@local_opt])
      -> int8#
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32#_indexed_by_int8#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> int8#
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32u#_indexed_by_int8#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> int8#
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32u#_indexed_by_int8#"
  end

  module Indexed_by_int16 = struct
    external get_int8
      :  (bigstring[@local_opt])
      -> int16#
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8#_indexed_by_int16#"

    external set_int8
      :  (bigstring[@local_opt])
      -> int16#
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8#_indexed_by_int16#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> int16#
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8u#_indexed_by_int16#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> int16#
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8u#_indexed_by_int16#"

    external get_int16
      :  (bigstring[@local_opt])
      -> int16#
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16#_indexed_by_int16#"

    external set_int16
      :  (bigstring[@local_opt])
      -> int16#
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16#_indexed_by_int16#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> int16#
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16u#_indexed_by_int16#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> int16#
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16u#_indexed_by_int16#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bigstring[@local_opt])
      -> int16#
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32#_indexed_by_int16#"

    external set_int32
      :  (bigstring[@local_opt])
      -> int16#
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32#_indexed_by_int16#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> int16#
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32u#_indexed_by_int16#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> int16#
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32u#_indexed_by_int16#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bigstring[@local_opt])
      -> int16#
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64#_indexed_by_int16#"

    external set_int64
      :  (bigstring[@local_opt])
      -> int16#
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64#_indexed_by_int16#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> int16#
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64u#_indexed_by_int16#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> int16#
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64u#_indexed_by_int16#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bigstring[@local_opt])
      -> int16#
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32#_indexed_by_int16#"

    external set_float32
      :  (bigstring[@local_opt])
      -> int16#
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32#_indexed_by_int16#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> int16#
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32u#_indexed_by_int16#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> int16#
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32u#_indexed_by_int16#"
  end

  module Indexed_by_int32 = struct
    external get_int8
      :  (bigstring[@local_opt])
      -> int32_u
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8#_indexed_by_int32#"

    external set_int8
      :  (bigstring[@local_opt])
      -> int32_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8#_indexed_by_int32#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> int32_u
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8u#_indexed_by_int32#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> int32_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8u#_indexed_by_int32#"

    external get_int16
      :  (bigstring[@local_opt])
      -> int32_u
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16#_indexed_by_int32#"

    external set_int16
      :  (bigstring[@local_opt])
      -> int32_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16#_indexed_by_int32#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> int32_u
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16u#_indexed_by_int32#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> int32_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16u#_indexed_by_int32#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bigstring[@local_opt])
      -> int32_u
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32#_indexed_by_int32#"

    external set_int32
      :  (bigstring[@local_opt])
      -> int32_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32#_indexed_by_int32#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> int32_u
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32u#_indexed_by_int32#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> int32_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32u#_indexed_by_int32#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bigstring[@local_opt])
      -> int32_u
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64#_indexed_by_int32#"

    external set_int64
      :  (bigstring[@local_opt])
      -> int32_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64#_indexed_by_int32#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> int32_u
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64u#_indexed_by_int32#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> int32_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64u#_indexed_by_int32#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bigstring[@local_opt])
      -> int32_u
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32#_indexed_by_int32#"

    external set_float32
      :  (bigstring[@local_opt])
      -> int32_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32#_indexed_by_int32#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> int32_u
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32u#_indexed_by_int32#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> int32_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32u#_indexed_by_int32#"
  end

  module Indexed_by_int64 = struct
    external get_int8
      :  (bigstring[@local_opt])
      -> int64_u
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8#_indexed_by_int64#"

    external set_int8
      :  (bigstring[@local_opt])
      -> int64_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8#_indexed_by_int64#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> int64_u
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8u#_indexed_by_int64#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> int64_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8u#_indexed_by_int64#"

    external get_int16
      :  (bigstring[@local_opt])
      -> int64_u
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16#_indexed_by_int64#"

    external set_int16
      :  (bigstring[@local_opt])
      -> int64_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16#_indexed_by_int64#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> int64_u
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16u#_indexed_by_int64#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> int64_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16u#_indexed_by_int64#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bigstring[@local_opt])
      -> int64_u
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32#_indexed_by_int64#"

    external set_int32
      :  (bigstring[@local_opt])
      -> int64_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32#_indexed_by_int64#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> int64_u
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32u#_indexed_by_int64#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> int64_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32u#_indexed_by_int64#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bigstring[@local_opt])
      -> int64_u
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64#_indexed_by_int64#"

    external set_int64
      :  (bigstring[@local_opt])
      -> int64_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64#_indexed_by_int64#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> int64_u
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64u#_indexed_by_int64#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> int64_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64u#_indexed_by_int64#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bigstring[@local_opt])
      -> int64_u
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32#_indexed_by_int64#"

    external set_float32
      :  (bigstring[@local_opt])
      -> int64_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32#_indexed_by_int64#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> int64_u
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32u#_indexed_by_int64#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> int64_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32u#_indexed_by_int64#"
  end

  module Indexed_by_nativeint = struct
    external get_int8
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8#_indexed_by_nativeint#"

    external set_int8
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8#_indexed_by_nativeint#"

    external unsafe_get_int8
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int8#
      @@ portable
      = "%caml_bigstring_geti8u#_indexed_by_nativeint#"

    external unsafe_set_int8
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int8#
      -> unit
      @@ portable
      = "%caml_bigstring_set8u#_indexed_by_nativeint#"

    external get_int16
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16#_indexed_by_nativeint#"

    external set_int16
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16#_indexed_by_nativeint#"

    external unsafe_get_int16
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int16#
      @@ portable
      = "%caml_bigstring_geti16u#_indexed_by_nativeint#"

    external unsafe_set_int16
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int16#
      -> unit
      @@ portable
      = "%caml_bigstring_set16u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int16_swap t ~pos = swap16 (get_int16 t pos)
    let[@zero_alloc] get_int16_noswap t ~pos = get_int16 t pos
    let get_int16_le = if Stdlib.Sys.big_endian then get_int16_swap else get_int16_noswap

    let[@inline always] [@zero_alloc] get_int16_le t ~pos =
      (get_int16_le [@inlined always]) t ~pos
    ;;

    let get_int16_be = if Stdlib.Sys.big_endian then get_int16_noswap else get_int16_swap

    let[@inline always] [@zero_alloc] get_int16_be t ~pos =
      (get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int16_swap t ~pos x = set_int16 t pos (swap16 x)
    let[@zero_alloc] set_int16_noswap t ~pos x = set_int16 t pos x
    let set_int16_le = if Stdlib.Sys.big_endian then set_int16_swap else set_int16_noswap

    let[@inline always] [@zero_alloc] set_int16_le t ~pos x =
      (set_int16_le [@inlined always]) t ~pos x
    ;;

    let set_int16_be = if Stdlib.Sys.big_endian then set_int16_noswap else set_int16_swap

    let[@inline always] [@zero_alloc] set_int16_be t ~pos x =
      (set_int16_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int16_swap t ~pos = swap16 (unsafe_get_int16 t pos)
    let[@zero_alloc] unsafe_get_int16_noswap t ~pos = unsafe_get_int16 t pos

    let unsafe_get_int16_le =
      if Stdlib.Sys.big_endian then unsafe_get_int16_swap else unsafe_get_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_le t ~pos =
      (unsafe_get_int16_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int16_be =
      if Stdlib.Sys.big_endian then unsafe_get_int16_noswap else unsafe_get_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int16_be t ~pos =
      (unsafe_get_int16_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int16_swap t ~pos x = unsafe_set_int16 t pos (swap16 x)
    let[@zero_alloc] unsafe_set_int16_noswap t ~pos x = unsafe_set_int16 t pos x

    let unsafe_set_int16_le =
      if Stdlib.Sys.big_endian then unsafe_set_int16_swap else unsafe_set_int16_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_le t ~pos x =
      (unsafe_set_int16_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int16_be =
      if Stdlib.Sys.big_endian then unsafe_set_int16_noswap else unsafe_set_int16_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int16_be t ~pos x =
      (unsafe_set_int16_be [@inlined always]) t ~pos x
    ;;

    external get_int32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32#_indexed_by_nativeint#"

    external set_int32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32#_indexed_by_nativeint#"

    external unsafe_get_int32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int32_u
      @@ portable
      = "%caml_bigstring_get32u#_indexed_by_nativeint#"

    external unsafe_set_int32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int32_u
      -> unit
      @@ portable
      = "%caml_bigstring_set32u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int32_swap t ~pos = swap32 (get_int32 t pos)
    let[@zero_alloc] get_int32_noswap t ~pos = get_int32 t pos
    let get_int32_le = if Stdlib.Sys.big_endian then get_int32_swap else get_int32_noswap

    let[@inline always] [@zero_alloc] get_int32_le t ~pos =
      (get_int32_le [@inlined always]) t ~pos
    ;;

    let get_int32_be = if Stdlib.Sys.big_endian then get_int32_noswap else get_int32_swap

    let[@inline always] [@zero_alloc] get_int32_be t ~pos =
      (get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int32_swap t ~pos x = set_int32 t pos (swap32 x)
    let[@zero_alloc] set_int32_noswap t ~pos x = set_int32 t pos x
    let set_int32_le = if Stdlib.Sys.big_endian then set_int32_swap else set_int32_noswap

    let[@inline always] [@zero_alloc] set_int32_le t ~pos x =
      (set_int32_le [@inlined always]) t ~pos x
    ;;

    let set_int32_be = if Stdlib.Sys.big_endian then set_int32_noswap else set_int32_swap

    let[@inline always] [@zero_alloc] set_int32_be t ~pos x =
      (set_int32_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int32_swap t ~pos = swap32 (unsafe_get_int32 t pos)
    let[@zero_alloc] unsafe_get_int32_noswap t ~pos = unsafe_get_int32 t pos

    let unsafe_get_int32_le =
      if Stdlib.Sys.big_endian then unsafe_get_int32_swap else unsafe_get_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_le t ~pos =
      (unsafe_get_int32_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int32_be =
      if Stdlib.Sys.big_endian then unsafe_get_int32_noswap else unsafe_get_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int32_be t ~pos =
      (unsafe_get_int32_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int32_swap t ~pos x = unsafe_set_int32 t pos (swap32 x)
    let[@zero_alloc] unsafe_set_int32_noswap t ~pos x = unsafe_set_int32 t pos x

    let unsafe_set_int32_le =
      if Stdlib.Sys.big_endian then unsafe_set_int32_swap else unsafe_set_int32_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_le t ~pos x =
      (unsafe_set_int32_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int32_be =
      if Stdlib.Sys.big_endian then unsafe_set_int32_noswap else unsafe_set_int32_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int32_be t ~pos x =
      (unsafe_set_int32_be [@inlined always]) t ~pos x
    ;;

    external get_int64
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64#_indexed_by_nativeint#"

    external set_int64
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64#_indexed_by_nativeint#"

    external unsafe_get_int64
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int64_u
      @@ portable
      = "%caml_bigstring_get64u#_indexed_by_nativeint#"

    external unsafe_set_int64
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> int64_u
      -> unit
      @@ portable
      = "%caml_bigstring_set64u#_indexed_by_nativeint#"

    let[@zero_alloc] get_int64_swap t ~pos = swap64 (get_int64 t pos)
    let[@zero_alloc] get_int64_noswap t ~pos = get_int64 t pos
    let get_int64_le = if Stdlib.Sys.big_endian then get_int64_swap else get_int64_noswap

    let[@inline always] [@zero_alloc] get_int64_le t ~pos =
      (get_int64_le [@inlined always]) t ~pos
    ;;

    let get_int64_be = if Stdlib.Sys.big_endian then get_int64_noswap else get_int64_swap

    let[@inline always] [@zero_alloc] get_int64_be t ~pos =
      (get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] set_int64_swap t ~pos x = set_int64 t pos (swap64 x)
    let[@zero_alloc] set_int64_noswap t ~pos x = set_int64 t pos x
    let set_int64_le = if Stdlib.Sys.big_endian then set_int64_swap else set_int64_noswap

    let[@inline always] [@zero_alloc] set_int64_le t ~pos x =
      (set_int64_le [@inlined always]) t ~pos x
    ;;

    let set_int64_be = if Stdlib.Sys.big_endian then set_int64_noswap else set_int64_swap

    let[@inline always] [@zero_alloc] set_int64_be t ~pos x =
      (set_int64_be [@inlined always]) t ~pos x
    ;;

    let[@zero_alloc] unsafe_get_int64_swap t ~pos = swap64 (unsafe_get_int64 t pos)
    let[@zero_alloc] unsafe_get_int64_noswap t ~pos = unsafe_get_int64 t pos

    let unsafe_get_int64_le =
      if Stdlib.Sys.big_endian then unsafe_get_int64_swap else unsafe_get_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_le t ~pos =
      (unsafe_get_int64_le [@inlined always]) t ~pos
    ;;

    let unsafe_get_int64_be =
      if Stdlib.Sys.big_endian then unsafe_get_int64_noswap else unsafe_get_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_get_int64_be t ~pos =
      (unsafe_get_int64_be [@inlined always]) t ~pos
    ;;

    let[@zero_alloc] unsafe_set_int64_swap t ~pos x = unsafe_set_int64 t pos (swap64 x)
    let[@zero_alloc] unsafe_set_int64_noswap t ~pos x = unsafe_set_int64 t pos x

    let unsafe_set_int64_le =
      if Stdlib.Sys.big_endian then unsafe_set_int64_swap else unsafe_set_int64_noswap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_le t ~pos x =
      (unsafe_set_int64_le [@inlined always]) t ~pos x
    ;;

    let unsafe_set_int64_be =
      if Stdlib.Sys.big_endian then unsafe_set_int64_noswap else unsafe_set_int64_swap
    ;;

    let[@inline always] [@zero_alloc] unsafe_set_int64_be t ~pos x =
      (unsafe_set_int64_be [@inlined always]) t ~pos x
    ;;

    external get_float32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32#_indexed_by_nativeint#"

    external set_float32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32#_indexed_by_nativeint#"

    external unsafe_get_float32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> float32_u
      @@ portable
      = "%caml_bigstring_getf32u#_indexed_by_nativeint#"

    external unsafe_set_float32
      :  (bigstring[@local_opt])
      -> nativeint_u
      -> float32_u
      -> unit
      @@ portable
      = "%caml_bigstring_setf32u#_indexed_by_nativeint#"
  end
end
(*$*)
