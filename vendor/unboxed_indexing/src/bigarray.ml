open! Base
module Bigarray = Stdlib.Bigarray
module Int8_u = Stdlib_stable.Int8_u
module Int16_u = Stdlib_stable.Int16_u
open Bigarray

(*$ Unboxed_indexing_cinaps.Bigarray.generate Impl *)
module Array1 = struct
  let[@zero_alloc] unsafe_get_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
    i1
    =
    Float32.Bigarray.Array1.unsafe_get t i1 |> Float32_u.of_float32
  ;;

  let[@zero_alloc] get_float32 (t : (float, float32_elt, c_layout) Bigarray.Array1.t) i1 =
    Float32.Bigarray.Array1.get t i1 |> Float32_u.of_float32
  ;;

  let[@zero_alloc] unsafe_set_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
    i1
    v
    =
    Float32.Bigarray.Array1.unsafe_set t i1 (Float32_u.to_float32 v)
  ;;

  let[@zero_alloc] set_float32 (t : (float, float32_elt, c_layout) Bigarray.Array1.t) i1 v
    =
    Float32.Bigarray.Array1.set t i1 (Float32_u.to_float32 v)
  ;;

  let[@zero_alloc] unsafe_get_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
    i1
    =
    Bigarray.Array1.unsafe_get t i1 |> Stdlib_upstream_compatible.Float_u.of_float
  ;;

  let[@zero_alloc] get_float64 (t : (float, float64_elt, c_layout) Bigarray.Array1.t) i1 =
    Bigarray.Array1.get t i1 |> Stdlib_upstream_compatible.Float_u.of_float
  ;;

  let[@zero_alloc] unsafe_set_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
    i1
    v
    =
    Bigarray.Array1.unsafe_set t i1 (Stdlib_upstream_compatible.Float_u.to_float v)
  ;;

  let[@zero_alloc] set_float64 (t : (float, float64_elt, c_layout) Bigarray.Array1.t) i1 v
    =
    Bigarray.Array1.set t i1 (Stdlib_upstream_compatible.Float_u.to_float v)
  ;;

  let[@zero_alloc] unsafe_get_int32
    (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
    i1
    =
    Bigarray.Array1.unsafe_get t i1 |> Stdlib_upstream_compatible.Int32_u.of_int32
  ;;

  let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 =
    Bigarray.Array1.get t i1 |> Stdlib_upstream_compatible.Int32_u.of_int32
  ;;

  let[@zero_alloc] unsafe_set_int32
    (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
    i1
    v
    =
    Bigarray.Array1.unsafe_set t i1 (Stdlib_upstream_compatible.Int32_u.to_int32 v)
  ;;

  let[@zero_alloc] set_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 v =
    Bigarray.Array1.set t i1 (Stdlib_upstream_compatible.Int32_u.to_int32 v)
  ;;

  let[@zero_alloc] unsafe_get_int64
    (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
    i1
    =
    Bigarray.Array1.unsafe_get t i1 |> Stdlib_upstream_compatible.Int64_u.of_int64
  ;;

  let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 =
    Bigarray.Array1.get t i1 |> Stdlib_upstream_compatible.Int64_u.of_int64
  ;;

  let[@zero_alloc] unsafe_set_int64
    (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
    i1
    v
    =
    Bigarray.Array1.unsafe_set t i1 (Stdlib_upstream_compatible.Int64_u.to_int64 v)
  ;;

  let[@zero_alloc] set_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 v =
    Bigarray.Array1.set t i1 (Stdlib_upstream_compatible.Int64_u.to_int64 v)
  ;;

  let[@zero_alloc] unsafe_get_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
    i1
    =
    Bigarray.Array1.unsafe_get t i1 |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
  ;;

  let[@zero_alloc] get_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
    i1
    =
    Bigarray.Array1.get t i1 |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
  ;;

  let[@zero_alloc] unsafe_set_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
    i1
    v
    =
    Bigarray.Array1.unsafe_set
      t
      i1
      (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
  ;;

  let[@zero_alloc] set_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
    i1
    v
    =
    Bigarray.Array1.set t i1 (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
  ;;
end

module Array2 = struct
  let[@zero_alloc] unsafe_get_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    =
    Float32.Bigarray.Array2.unsafe_get t i1 i2 |> Float32_u.of_float32
  ;;

  let[@zero_alloc] get_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    =
    Float32.Bigarray.Array2.get t i1 i2 |> Float32_u.of_float32
  ;;

  let[@zero_alloc] unsafe_set_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    v
    =
    Float32.Bigarray.Array2.unsafe_set t i1 i2 (Float32_u.to_float32 v)
  ;;

  let[@zero_alloc] set_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    v
    =
    Float32.Bigarray.Array2.set t i1 i2 (Float32_u.to_float32 v)
  ;;

  let[@zero_alloc] unsafe_get_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    =
    Bigarray.Array2.unsafe_get t i1 i2 |> Stdlib_upstream_compatible.Float_u.of_float
  ;;

  let[@zero_alloc] get_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    =
    Bigarray.Array2.get t i1 i2 |> Stdlib_upstream_compatible.Float_u.of_float
  ;;

  let[@zero_alloc] unsafe_set_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    v
    =
    Bigarray.Array2.unsafe_set t i1 i2 (Stdlib_upstream_compatible.Float_u.to_float v)
  ;;

  let[@zero_alloc] set_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    v
    =
    Bigarray.Array2.set t i1 i2 (Stdlib_upstream_compatible.Float_u.to_float v)
  ;;

  let[@zero_alloc] unsafe_get_int32
    (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    =
    Bigarray.Array2.unsafe_get t i1 i2 |> Stdlib_upstream_compatible.Int32_u.of_int32
  ;;

  let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array2.t) i1 i2 =
    Bigarray.Array2.get t i1 i2 |> Stdlib_upstream_compatible.Int32_u.of_int32
  ;;

  let[@zero_alloc] unsafe_set_int32
    (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    v
    =
    Bigarray.Array2.unsafe_set t i1 i2 (Stdlib_upstream_compatible.Int32_u.to_int32 v)
  ;;

  let[@zero_alloc] set_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array2.t) i1 i2 v =
    Bigarray.Array2.set t i1 i2 (Stdlib_upstream_compatible.Int32_u.to_int32 v)
  ;;

  let[@zero_alloc] unsafe_get_int64
    (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    =
    Bigarray.Array2.unsafe_get t i1 i2 |> Stdlib_upstream_compatible.Int64_u.of_int64
  ;;

  let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array2.t) i1 i2 =
    Bigarray.Array2.get t i1 i2 |> Stdlib_upstream_compatible.Int64_u.of_int64
  ;;

  let[@zero_alloc] unsafe_set_int64
    (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    v
    =
    Bigarray.Array2.unsafe_set t i1 i2 (Stdlib_upstream_compatible.Int64_u.to_int64 v)
  ;;

  let[@zero_alloc] set_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array2.t) i1 i2 v =
    Bigarray.Array2.set t i1 i2 (Stdlib_upstream_compatible.Int64_u.to_int64 v)
  ;;

  let[@zero_alloc] unsafe_get_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    =
    Bigarray.Array2.unsafe_get t i1 i2
    |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
  ;;

  let[@zero_alloc] get_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    =
    Bigarray.Array2.get t i1 i2 |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
  ;;

  let[@zero_alloc] unsafe_set_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    v
    =
    Bigarray.Array2.unsafe_set
      t
      i1
      i2
      (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
  ;;

  let[@zero_alloc] set_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
    i1
    i2
    v
    =
    Bigarray.Array2.set t i1 i2 (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
  ;;
end

module Array3 = struct
  let[@zero_alloc] unsafe_get_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    =
    Float32.Bigarray.Array3.unsafe_get t i1 i2 i3 |> Float32_u.of_float32
  ;;

  let[@zero_alloc] get_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    =
    Float32.Bigarray.Array3.get t i1 i2 i3 |> Float32_u.of_float32
  ;;

  let[@zero_alloc] unsafe_set_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Float32.Bigarray.Array3.unsafe_set t i1 i2 i3 (Float32_u.to_float32 v)
  ;;

  let[@zero_alloc] set_float32
    (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Float32.Bigarray.Array3.set t i1 i2 i3 (Float32_u.to_float32 v)
  ;;

  let[@zero_alloc] unsafe_get_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    =
    Bigarray.Array3.unsafe_get t i1 i2 i3 |> Stdlib_upstream_compatible.Float_u.of_float
  ;;

  let[@zero_alloc] get_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    =
    Bigarray.Array3.get t i1 i2 i3 |> Stdlib_upstream_compatible.Float_u.of_float
  ;;

  let[@zero_alloc] unsafe_set_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Bigarray.Array3.unsafe_set t i1 i2 i3 (Stdlib_upstream_compatible.Float_u.to_float v)
  ;;

  let[@zero_alloc] set_float64
    (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Bigarray.Array3.set t i1 i2 i3 (Stdlib_upstream_compatible.Float_u.to_float v)
  ;;

  let[@zero_alloc] unsafe_get_int32
    (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    =
    Bigarray.Array3.unsafe_get t i1 i2 i3 |> Stdlib_upstream_compatible.Int32_u.of_int32
  ;;

  let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array3.t) i1 i2 i3
    =
    Bigarray.Array3.get t i1 i2 i3 |> Stdlib_upstream_compatible.Int32_u.of_int32
  ;;

  let[@zero_alloc] unsafe_set_int32
    (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Bigarray.Array3.unsafe_set t i1 i2 i3 (Stdlib_upstream_compatible.Int32_u.to_int32 v)
  ;;

  let[@zero_alloc] set_int32
    (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Bigarray.Array3.set t i1 i2 i3 (Stdlib_upstream_compatible.Int32_u.to_int32 v)
  ;;

  let[@zero_alloc] unsafe_get_int64
    (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    =
    Bigarray.Array3.unsafe_get t i1 i2 i3 |> Stdlib_upstream_compatible.Int64_u.of_int64
  ;;

  let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array3.t) i1 i2 i3
    =
    Bigarray.Array3.get t i1 i2 i3 |> Stdlib_upstream_compatible.Int64_u.of_int64
  ;;

  let[@zero_alloc] unsafe_set_int64
    (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Bigarray.Array3.unsafe_set t i1 i2 i3 (Stdlib_upstream_compatible.Int64_u.to_int64 v)
  ;;

  let[@zero_alloc] set_int64
    (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Bigarray.Array3.set t i1 i2 i3 (Stdlib_upstream_compatible.Int64_u.to_int64 v)
  ;;

  let[@zero_alloc] unsafe_get_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    =
    Bigarray.Array3.unsafe_get t i1 i2 i3
    |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
  ;;

  let[@zero_alloc] get_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    =
    Bigarray.Array3.get t i1 i2 i3 |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
  ;;

  let[@zero_alloc] unsafe_set_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Bigarray.Array3.unsafe_set
      t
      i1
      i2
      i3
      (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
  ;;

  let[@zero_alloc] set_nativeint
    (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
    i1
    i2
    i3
    v
    =
    Bigarray.Array3.set t i1 i2 i3 (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
  ;;
end

module Indexed_by_int8 = struct
  module Array1 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Float32.Bigarray.Array1.unsafe_get t (Int8_u.to_int i1) |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32 (t : (float, float32_elt, c_layout) Bigarray.Array1.t) i1
      =
      Float32.Bigarray.Array1.get t (Int8_u.to_int i1) |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.set t (Int8_u.to_int i1) (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64 (t : (float, float64_elt, c_layout) Bigarray.Array1.t) i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int8_u.to_int i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Int8_u.to_int i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int8_u.to_int i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int8_u.to_int i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Int8_u.to_int i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int8_u.to_int i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int8_u.to_int i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Int8_u.to_int i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int8_u.to_int i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Int8_u.to_int i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int8_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int8_u.to_int i1) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int8_u.to_int i1) v
    ;;
  end

  module Array2 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 v =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int8_u.to_int i1) (Int8_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int8_u.to_int i1) (Int8_u.to_int i2) v
    ;;
  end

  module Array3 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 v =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int8_u.to_int i1)
        (Int8_u.to_int i2)
        (Int8_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int8_u.to_int i1) (Int8_u.to_int i2) (Int8_u.to_int i3) v
    ;;
  end
end

module Indexed_by_int16 = struct
  module Array1 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Float32.Bigarray.Array1.unsafe_get t (Int16_u.to_int i1) |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32 (t : (float, float32_elt, c_layout) Bigarray.Array1.t) i1
      =
      Float32.Bigarray.Array1.get t (Int16_u.to_int i1) |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.set t (Int16_u.to_int i1) (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64 (t : (float, float64_elt, c_layout) Bigarray.Array1.t) i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int16_u.to_int i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Int16_u.to_int i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int16_u.to_int i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int16_u.to_int i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Int16_u.to_int i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int16_u.to_int i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int16_u.to_int i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Int16_u.to_int i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int16_u.to_int i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Int16_u.to_int i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int16_u.to_int i1)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int16_u.to_int i1) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int16_u.to_int i1) v
    ;;
  end

  module Array2 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 v =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int16_u.to_int i1) (Int16_u.to_int i2)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int16_u.to_int i1) (Int16_u.to_int i2) v
    ;;
  end

  module Array3 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 v =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int16_u.to_int i1)
        (Int16_u.to_int i2)
        (Int16_u.to_int i3)
        v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set t (Int16_u.to_int i1) (Int16_u.to_int i2) (Int16_u.to_int i3) v
    ;;
  end
end

module Indexed_by_int32 = struct
  module Array1 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Float32.Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32 (t : (float, float32_elt, c_layout) Bigarray.Array1.t) i1
      =
      Float32.Bigarray.Array1.get t (Int32_u.to_int_exn i1) |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.set t (Int32_u.to_int_exn i1) (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64 (t : (float, float64_elt, c_layout) Bigarray.Array1.t) i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Int32_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Int32_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Int32_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Int32_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int32_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int32_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int32_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int32_u.to_int_exn i1) v
    ;;
  end

  module Array2 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 v =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int32_u.to_int_trunc i1) (Int32_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int32_u.to_int_exn i1) (Int32_u.to_int_exn i2) v
    ;;
  end

  module Array3 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 v =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int32_u.to_int_trunc i1)
        (Int32_u.to_int_trunc i2)
        (Int32_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int32_u.to_int_exn i1)
        (Int32_u.to_int_exn i2)
        (Int32_u.to_int_exn i3)
        v
    ;;
  end
end

module Indexed_by_int64 = struct
  module Array1 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Float32.Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32 (t : (float, float32_elt, c_layout) Bigarray.Array1.t) i1
      =
      Float32.Bigarray.Array1.get t (Int64_u.to_int_exn i1) |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.set t (Int64_u.to_int_exn i1) (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64 (t : (float, float64_elt, c_layout) Bigarray.Array1.t) i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Int64_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Int64_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Int64_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Int64_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Int64_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Int64_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Int64_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Int64_u.to_int_exn i1) v
    ;;
  end

  module Array2 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 v =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set t (Int64_u.to_int_trunc i1) (Int64_u.to_int_trunc i2) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Int64_u.to_int_exn i1) (Int64_u.to_int_exn i2) v
    ;;
  end

  module Array3 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 v =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Int64_u.to_int_trunc i1)
        (Int64_u.to_int_trunc i2)
        (Int64_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Int64_u.to_int_exn i1)
        (Int64_u.to_int_exn i2)
        (Int64_u.to_int_exn i3)
        v
    ;;
  end
end

module Indexed_by_nativeint = struct
  module Array1 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Float32.Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32 (t : (float, float32_elt, c_layout) Bigarray.Array1.t) i1
      =
      Float32.Bigarray.Array1.get t (Nativeint_u.to_int_exn i1) |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Float32.Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64 (t : (float, float64_elt, c_layout) Bigarray.Array1.t) i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Nativeint_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Nativeint_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set
        t
        (Nativeint_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array1.t) i1 v =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set
        t
        (Nativeint_u.to_int_exn i1)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.unsafe_get t (Nativeint_u.to_int_trunc i1)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      =
      Bigarray.Array1.get t (Nativeint_u.to_int_exn i1)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.unsafe_set t (Nativeint_u.to_int_trunc i1) v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array1.t)
      i1
      v
      =
      Bigarray.Array1.set t (Nativeint_u.to_int_exn i1) v
    ;;
  end

  module Array2 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Float32.Bigarray.Array2.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Float32.Bigarray.Array2.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32 (t : (int32, int32_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64 (t : (int64, int64_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array2.t) i1 i2 v =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      =
      Bigarray.Array2.get t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array2.t)
      i1
      i2
      v
      =
      Bigarray.Array2.set t (Nativeint_u.to_int_exn i1) (Nativeint_u.to_int_exn i2) v
    ;;
  end

  module Array3 = struct
    let unsafe_get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let get_float16 (t : (float, float16_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_float16
      (t : (float, float16_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] get_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Float32.Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
      |> Float32_u.of_float32
    ;;

    let[@zero_alloc] unsafe_set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] set_float32
      (t : (float, float32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Float32.Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        (Float32_u.to_float32 v)
    ;;

    let[@zero_alloc] unsafe_get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] get_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Float_u.of_float
    ;;

    let[@zero_alloc] unsafe_set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] set_float64
      (t : (float, float64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Float_u.to_float v)
    ;;

    let[@zero_alloc] unsafe_get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int8_signed
      (t : (int, int8_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int8_unsigned
      (t : (int, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int16_signed
      (t : (int, int16_signed_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int16_unsigned
      (t : (int, int16_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] get_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Int32_u.of_int32
    ;;

    let[@zero_alloc] unsafe_set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] set_int32
      (t : (int32, int32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Int32_u.to_int32 v)
    ;;

    let[@zero_alloc] unsafe_get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] get_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Int64_u.of_int64
    ;;

    let[@zero_alloc] unsafe_set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] set_int64
      (t : (int64, int64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Int64_u.to_int64 v)
    ;;

    let[@zero_alloc] unsafe_get_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_int
      (t : (int, int_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_int (t : (int, int_elt, c_layout) Bigarray.Array3.t) i1 i2 i3 v =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] get_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
      |> Stdlib_upstream_compatible.Nativeint_u.of_nativeint
    ;;

    let[@zero_alloc] unsafe_set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let[@zero_alloc] set_nativeint
      (t : (nativeint, nativeint_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        (Stdlib_upstream_compatible.Nativeint_u.to_nativeint v)
    ;;

    let unsafe_get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let get_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_complex32
      (t : (Stdlib.Complex.t, complex32_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;

    let unsafe_get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let get_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_complex64
      (t : (Stdlib.Complex.t, complex64_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;

    let[@zero_alloc] unsafe_get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.unsafe_get
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
    ;;

    let[@zero_alloc] get_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      =
      Bigarray.Array3.get
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
    ;;

    let[@zero_alloc] unsafe_set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.unsafe_set
        t
        (Nativeint_u.to_int_trunc i1)
        (Nativeint_u.to_int_trunc i2)
        (Nativeint_u.to_int_trunc i3)
        v
    ;;

    let[@zero_alloc] set_char
      (t : (char, int8_unsigned_elt, c_layout) Bigarray.Array3.t)
      i1
      i2
      i3
      v
      =
      Bigarray.Array3.set
        t
        (Nativeint_u.to_int_exn i1)
        (Nativeint_u.to_int_exn i2)
        (Nativeint_u.to_int_exn i3)
        v
    ;;
  end
end
(*$*)
