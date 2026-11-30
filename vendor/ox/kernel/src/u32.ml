open! Base
open Numeric_types

type t = u32

(*$
  Ox_kernel_cinaps.Int.generate
    ~module_name:"U32"
    ~size_bits:32
    ~literal_suffix:"l"
    Unsigned
    ~include_constants:true
*)
let size = 32
let min_value_i64 = #0L
let max_value_i64 = I64.O.((#1L lsl size) - #1L)

(* [i64] conversions *)

external to_i64 : t -> I64.t @@ portable = "%int64#_of_int32#"

let[@inline] to_i64 t =
  let open I64.O in
  to_i64 t land ((I64.one lsl size) - I64.one)
;;

external of_i64_trunc : I64.t -> t @@ portable = "%int32#_of_int64#"

let[@inline] of_i64_exn i =
  let open I64.O in
  if i >= min_value_i64 && i <= max_value_i64
  then of_i64_trunc i
  else (
    match
      Printf.failwithf "U32.of_i64_exn got integer out of range: %s" (I64.to_string i) ()
    with
    | (_ : Nothing.t) -> .)
;;

(* [i32] conversions *)

external of_i32_wrapping : int32_u -> t @@ portable = "%identity"

let _ = of_i32_wrapping

external to_i32_wrapping : t -> int32_u @@ portable = "%identity"

let _ = to_i32_wrapping

(* derivers *)

[%%template
[@@@mode.default l = (global, local)]

external compare : t @ l -> t @ l -> int @@ portable = "%int32#_unsigned_compare"
external equal : t @ l -> t @ l -> bool @@ portable = "%int32#_equal"]

let%template[@alloc a = (heap, stack)] sexp_of_t t =
  (I64.sexp_of_t [@alloc a]) (to_i64 t) [@exclave_if_stack a]
;;

let t_of_sexp sexp =
  let i = I64.t_of_sexp sexp in
  try of_i64_exn i with
  | exn ->
    (match Sexplib0.Sexp_conv.of_sexp_error_exn exn sexp with
     | (_ : Nothing.t) -> .)
;;

(* constants *)

let zero = of_i32_wrapping #0l
let one = of_i32_wrapping #1l
let min_value = of_i64_trunc min_value_i64
let max_value = of_i64_trunc max_value_i64
let num_bits = of_i32_wrapping #32l

(* quickcheck *)

include struct
  open Base_quickcheck

  let quickcheck_generator =
    (Generator.Via_thunk.map [@mode portable]) Generator.int32 ~f:(fun f () ->
      of_i32_wrapping @@ I32.unbox (f ()))
  ;;

  let quickcheck_observer =
    (Observer.Via_thunk.unmap [@mode portable]) Observer.int32 ~f:(fun f () ->
      I32.box @@ to_i32_wrapping (f ()))
  ;;

  let quickcheck_shrinker =
    (Shrinker.Via_thunk.map [@mode portable])
      Shrinker.int32
      ~f:(fun f () -> of_i32_wrapping @@ I32.unbox (f ()))
      ~f_inverse:(fun f () -> I32.box @@ to_i32_wrapping (f ()))
  ;;
end
(*$*)

let[@inline] of_int_trunc x = of_i32_wrapping (I32.of_int_trunc x)
let[@inline] to_int_exn x = I32.to_int_exn (to_i32_wrapping x)
let[@inline] to_int_trunc x = I32.to_int_trunc (to_i32_wrapping x)

let[@inline] to_int_trunc t =
  (* This branch is inlined *)
  if Sys.int_size_in_bits > size
  then
    let open Int.O in
    (* Native 64-bit code path. Must remove any sign extension *)
    to_int_trunc t land ((1 lsl size) - 1)
  else (* jsoo / wasoo code path *)
    to_int_trunc t
;;

let[@inline] to_int_exn t =
  (* This branch is inlined *)
  if Sys.int_size_in_bits > size
  then
    let open Int.O in
    (* Native 64-bit code path. Must remove any sign extension *)
    to_int_exn t land ((1 lsl size) - 1)
  else (
    (* jsoo / wasoo code path *)
    let i64 = to_i64 t in
    if I64.O.(i64 <= I64.of_int Int.max_value)
    then to_int_trunc t
    else Printf.failwithf "U32.to_int_exn got u32 out of range: %s" (I64.to_string i64) ())
;;

let[@inline] of_int_exn i =
  (* Do the bounds-check in [i64], since [max_value] does not fit in an [int] on 32-bit
     systems *)
  let open I64.O in
  let i64 = I64.of_int i in
  if i64 >= #0L && i64 <= max_value_i64
  then of_int_trunc i
  else (
    match Printf.failwithf "U32.of_int_exn got integer out of range: %d" i () with
    | (_ : Nothing.t) -> .)
;;

external globalize : t @ local -> t @@ portable = "%identity"
