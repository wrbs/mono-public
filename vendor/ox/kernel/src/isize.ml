open! Base
include Nativeint_u

external to_i64 : t -> int64_u @@ portable = "%int64#_of_nativeint#"
external of_i64_trunc : int64_u -> t @@ portable = "%nativeint#_of_int64#"

let num_bits = unbox num_bits

external of_i32 : int32_u -> t @@ portable = "%nativeint#_of_int32#"
external to_i32_trunc : t -> int32_u @@ portable = "%int32#_of_nativeint#"

let[@inline] of_i32_exn t = of_int32_exn (I32.box t)
let[@inline] to_i32_exn t = I32.unbox (to_int32_exn t)
let[@inline] of_i64_exn t = of_int64_exn (I64.box t)
let[@inline] of_f64 t = of_float (Float_u.to_float t)

external to_f64 : t -> float# @@ portable = "%float#_of_nativeint#"
external of_f64_unchecked : float# -> t @@ portable = "%nativeint#_of_float#"

let[@inline] of_bool b = b |> Bool.to_int |> of_int
let to_float = `prefer_to_f64
let of_float = `prefer_of_f64
let of_float_unchecked = `prefer_of_f64_unchecked
let to_int64 = `prefer_to_i64
let of_int64_trunc = `prefer_of_i64_trunc
let of_int64_exn = `prefer_of_i64_exn
let of_int32 = `prefer_of_i32
let of_int32_exn = `prefer_of_i32_exn
let to_int32 = `prefer_to_i32_exn
let to_int32_exn = `prefer_to_i32_exn
let to_int32_trunc = `prefer_to_i32_trunc
let of_nativeint = `prefer_unbox
let to_nativeint = `prefer_box
let of_nativeint_exn = `prefer_unbox
let to_nativeint_exn = `prefer_box
