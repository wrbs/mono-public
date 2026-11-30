open! Base
include Float_u

module Option = struct
  include Option

  let%template[@alloc a @ l = (heap_global, stack_local)] [@inline] box t =
    (Packed_float_option.Unboxed.box [@mode l]) t [@exclave_if_local l]
  ;;

  let unbox = [%eta1 Packed_float_option.Unboxed.unbox]
end

external to_f32 : t -> float32_u @@ portable = "%float32#_of_float#"
external of_f32 : float32_u -> t @@ portable = "%float#_of_float32#"

let[@inline] to_i64 t = I64.unbox (to_int64 t)

external of_i64 : int64_u -> t @@ portable = "%float#_of_int64#"

let to_float32_u = `prefer_to_f32
let of_float32_u = `prefer_of_f32
let to_int64 = `prefer_to_i64
let of_int64 = `prefer_of_i64
let to_float = `prefer_box
let of_float = `prefer_unbox
