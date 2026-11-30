open! Base
include Float32_u

external to_f64 : t -> float# @@ portable = "%float#_of_float32#"
external of_f64 : float# -> t @@ portable = "%float32#_of_float#"

let to_i64 = [%eta1 to_int64_u]

external of_i64 : int64_u -> t @@ portable = "%float32#_of_int64#"

let to_float = `prefer_to_f64
let of_float = `prefer_of_f64
let to_float_u = `prefer_to_f64
let of_float_u = `prefer_of_f64
let to_int64 = `prefer_to_i64
let of_int64 = `prefer_of_i64
let to_int64_u = `prefer_to_i64
let of_int64_u = `prefer_of_i64
let to_float32 = `prefer_box
let of_float32 = `prefer_unbox
