open! Base
include Int64_u

external of_isize : nativeint_u -> t @@ portable = "%int64#_of_nativeint#"
external of_i32 : int32_u -> t @@ portable = "%int64#_of_int32#"
external to_i32_trunc : t -> int32_u @@ portable = "%int32#_of_int64#"

let to_i32_exn = [%eta1 Int32_u.of_int64_u_exn]
let[@inline] [@zero_alloc] to_isize_exn t = Nativeint_u.unbox (to_nativeint_exn t)

external to_isize_trunc : t -> nativeint_u @@ portable = "%nativeint#_of_int64#"

let of_f64 = [%eta1 of_float]

external to_f64 : t -> float# @@ portable = "%float#_of_int64#"
external of_f64_unchecked : float# -> t @@ portable = "%int64#_of_float#"

let bits_of_f64 = [%eta1 bits_of_float]
let f64_of_bits = [%eta1 float_of_bits]
let to_float = `prefer_to_f64
let of_float = `prefer_of_f64
let of_float_unchecked = `prefer_of_f64_unchecked
let bits_of_float = `prefer_bits_of_f64
let float_of_bits = `prefer_f64_of_bits
let of_int32 = `prefer_of_i32
let of_int32_exn = `prefer_of_i32
let to_int32 = `prefer_to_i32_exn
let to_int32_exn = `prefer_to_i32_exn
let to_int32_trunc = `prefer_to_i32_trunc
let of_nativeint = `prefer_of_isize
let of_nativeint_exn = `prefer_of_isize
let to_nativeint = `prefer_to_isize_exn
let to_nativeint_exn = `prefer_to_isize_exn
let to_nativeint_trunc = `prefer_to_isize_trunc
let to_int64 = `prefer_box
let of_int64 = `prefer_unbox
let of_int64_exn = `prefer_unbox
let num_bits = unbox num_bits
