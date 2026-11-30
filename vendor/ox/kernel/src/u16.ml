open! Base
open Numeric_types

type t = u16

(*$
  Ox_kernel_cinaps.Int.generate
    ~module_name:"U16"
    ~size_bits:16
    ~literal_suffix:"S"
    Unsigned
    ~include_constants:false
*)
let size = 16
let min_value_i64 = #0L
let max_value_i64 = I64.O.((#1L lsl size) - #1L)

(* [int] conversions *)

external to_int : t -> Int.t @@ portable = "%int_of_int16#"

let[@inline] to_int t =
  let open Int.O in
  to_int t land ((Int.one lsl size) - Int.one)
;;

external of_int_trunc : Int.t -> t @@ portable = "%int16#_of_int"

let[@inline] of_int_exn i =
  let open Int.O in
  if i >= I64.to_int_trunc min_value_i64 && i <= I64.to_int_trunc max_value_i64
  then of_int_trunc i
  else (
    match
      Printf.failwithf "U16.of_int_exn got integer out of range: %s" (Int.to_string i) ()
    with
    | (_ : Nothing.t) -> .)
;;

(* [i64] conversions *)

external to_i64 : t -> I64.t @@ portable = "%int64#_of_int16#"

let[@inline] to_i64 t =
  let open I64.O in
  to_i64 t land ((I64.one lsl size) - I64.one)
;;

external of_i64_trunc : I64.t -> t @@ portable = "%int16#_of_int64#"

let[@inline] of_i64_exn i =
  let open I64.O in
  if i >= min_value_i64 && i <= max_value_i64
  then of_i64_trunc i
  else (
    match
      Printf.failwithf "U16.of_i64_exn got integer out of range: %s" (I64.to_string i) ()
    with
    | (_ : Nothing.t) -> .)
;;

(* [i16] conversions *)

external of_i16_wrapping : int16# -> t @@ portable = "%identity"

let _ = of_i16_wrapping

external to_i16_wrapping : t -> int16# @@ portable = "%identity"

let _ = to_i16_wrapping

(* derivers *)

[%%template
[@@@mode.default l = (global, local)]

external compare : t @ l -> t @ l -> int @@ portable = "%int16#_unsigned_compare"
external equal : t @ l -> t @ l -> bool @@ portable = "%int16#_equal"]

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

(* quickcheck *)

include struct
  open Base_quickcheck

  let quickcheck_generator =
    (Generator.Via_thunk.map [@mode portable]) Generator.int64 ~f:(fun f () ->
      (fun x -> I64.unbox x |> of_i64_trunc) (f ()))
  ;;

  let quickcheck_observer =
    (Observer.Via_thunk.unmap [@mode portable]) Observer.int64 ~f:(fun f () ->
      (fun x -> to_i64 x |> I64.box) (f ()))
  ;;

  let quickcheck_shrinker =
    (Shrinker.Via_thunk.map [@mode portable])
      Shrinker.int64
      ~f:(fun f () -> (fun x -> I64.unbox x |> of_i64_trunc) (f ()))
      ~f_inverse:(fun f () -> (fun x -> to_i64 x |> I64.box) (f ()))
  ;;
end
(*$*)

let _ = compare
let _ = equal

include U16_0.Constants
include U16_0.Never_overflows

(* See comment on [I16.bswap]. *)
let[@inline] bswap t = to_i16_wrapping t |> I16.bswap |> of_i16_wrapping

module O = struct
  include U16_0.O.Never_overflows
end

module Wrapping = struct
  type nonrec t = t

  include U16_0.Constants
  include U16_0.May_overflow_past_max_int
  include U16_0.May_overflow_past_min_int
  include U16_0.Never_overflows

  (* See comment on [I16.bswap]. *)
  let[@inline] bswap t = to_i16_wrapping t |> I16.bswap |> of_i16_wrapping

  module O = struct
    include U16_0.O.May_overflow_past_max_int
    include U16_0.O.May_overflow_past_min_int
    include U16_0.O.Never_overflows
  end
end

module Checked =
  Int_helpers.Unsigned.Make_checked [@kind bits16]
    (Wrapping)
    (struct
      type double = U32_0.t

      include U32_0

      let of_single x =
        bit_and (of_i32 #0x0000FFFFl) (of_i32 (I32_0.of_i16 (U16_0.to_i16 x)))
      ;;

      let to_single x = U16_0.of_i16 (I16_0.of_i32 (U32_0.to_i32 x))

      let to_single_exn x =
        (Int_helpers.to_single_exn [@kind bits16]) ~equal ~of_single ~to_single x
      ;;
    end)

module For_testing = struct
  include U16_0.Conversions
end
