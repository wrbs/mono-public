open! Base
include Int32_u

type t = int32_u

(*$
  Ox_kernel_cinaps.Int.generate
    ~module_name:"I32"
    ~size_bits:32
    ~literal_suffix:"l"
    Signed
    ~include_constants:true
*)
let size = 32
let min_value_i64 = I64.O.(-(#1L lsl Int.O.(size - 1)))
let max_value_i64 = I64.O.((#1L lsl Int.O.(size - 1)) - #1L)

(* [i64] conversions *)

external to_i64 : t -> I64.t @@ portable = "%int64#_of_int32#"
external of_i64_trunc : I64.t -> t @@ portable = "%int32#_of_int64#"

let[@inline] of_i64_exn i =
  let open I64.O in
  if i >= min_value_i64 && i <= max_value_i64
  then of_i64_trunc i
  else (
    match
      Printf.failwithf "I32.of_i64_exn got integer out of range: %s" (I64.to_string i) ()
    with
    | (_ : Nothing.t) -> .)
;;

(* derivers *)

[%%template
[@@@mode.default l = (global, local)]

external compare : t @ l -> t @ l -> int @@ portable = "%int32#_compare"
external equal : t @ l -> t @ l -> bool @@ portable = "%int32#_equal"]

let%template[@alloc a = (heap, stack)] sexp_of_t t =
  (I64.sexp_of_t [@alloc a]) (to_i64 t) [@exclave_if_stack a]
;;

let t_of_sexp sexp =
  let[@inline] of_sexp_error reason =
    match Sexplib0.Sexp_conv.of_sexp_error reason sexp with
    | (_ : Nothing.t) -> .
  in
  match sexp with
  | Atom atom ->
    (try Int32_u.of_string atom with
     | exn -> of_sexp_error ("i32_of_sexp: " ^ Exn.to_string exn))
  | List _ -> of_sexp_error "i32_of_sexp: atom needed"
;;

(* constants *)

let zero = #0l
let one = #1l
let minus_one = -#1l
let min_value = of_i64_trunc min_value_i64
let max_value = of_i64_trunc max_value_i64
let num_bits = #32l

(* quickcheck *)

include struct
  open Base_quickcheck

  let quickcheck_generator =
    (Generator.Via_thunk.map [@mode portable]) Generator.int32 ~f:(fun f () ->
      unbox (f ()))
  ;;

  let quickcheck_observer =
    (Observer.Via_thunk.unmap [@mode portable]) Observer.int32 ~f:(fun f () -> box (f ()))
  ;;

  let quickcheck_shrinker =
    (Shrinker.Via_thunk.map [@mode portable])
      Shrinker.int32
      ~f:(fun f () -> unbox (f ()))
      ~f_inverse:(fun f () -> box (f ()))
  ;;
end
(*$*)

external to_int_trunc : t -> int @@ portable = "%int_of_int32#"

let to_int_exn = [%eta1 to_int_exn]

external of_int_trunc : int -> t @@ portable = "%int32#_of_int"

let of_int_exn = [%eta1 of_int_exn]
let[@inline] of_f64 t = of_float (Float_u.to_float t)

external to_f64 : t -> float# @@ portable = "%float#_of_int32#"
external of_f64_unchecked : float# -> t @@ portable = "%int32#_of_float#"

let[@inline] bits_of_f64 t = bits_of_float (Float_u.to_float t)
let[@inline] f64_of_bits t = Float_u.of_float (float_of_bits t)
let[@inline] of_isize_exn t = of_nativeint_exn (Nativeint_u.box t)
let[@inline] to_isize_exn t = Nativeint_u.unbox (to_nativeint_exn t)

external of_isize_trunc : nativeint_u -> t @@ portable = "%int32#_of_nativeint#"
external to_isize : t -> nativeint_u @@ portable = "%nativeint#_of_int32#"

let to_float = `prefer_to_f64
let of_float = `prefer_of_f64
let of_float_unchecked = `prefer_of_f64_unchecked
let bits_of_float = `prefer_bits_of_f64
let float_of_bits = `prefer_f64_of_bits
let to_int64_u = `prefer_to_i64
let of_int64_u_trunc = `prefer_of_i64_trunc
let of_int64_u_exn = `prefer_of_i64_exn
let of_int64_trunc = `prefer_of_i64_trunc
let of_int64_exn = `prefer_of_i64_exn
let of_int32_exn = `prefer_unbox
let to_int32_exn = `prefer_box
let to_int64 = `prefer_to_i64
let of_nativeint_exn = `prefer_of_isize_exn
let to_nativeint_exn = `prefer_to_isize_exn
let of_nativeint_trunc = `prefer_of_isize_trunc
let to_nativeint = `prefer_to_isize
let to_int32 = `prefer_box
let of_int32 = `prefer_unbox
