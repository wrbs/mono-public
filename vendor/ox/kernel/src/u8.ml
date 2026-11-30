open! Base
open Numeric_types

type t = u8

(*$
  Ox_kernel_cinaps.Int.generate
    ~module_name:"U8"
    ~size_bits:8
    ~literal_suffix:"s"
    Unsigned
    ~include_constants:false
*)
let size = 8
let min_value_i64 = #0L
let max_value_i64 = I64.O.((#1L lsl size) - #1L)

(* [int] conversions *)

external to_int : t -> Int.t @@ portable = "%int_of_int8#"

let[@inline] to_int t =
  let open Int.O in
  to_int t land ((Int.one lsl size) - Int.one)
;;

external of_int_trunc : Int.t -> t @@ portable = "%int8#_of_int"

let[@inline] of_int_exn i =
  let open Int.O in
  if i >= I64.to_int_trunc min_value_i64 && i <= I64.to_int_trunc max_value_i64
  then of_int_trunc i
  else (
    match
      Printf.failwithf "U8.of_int_exn got integer out of range: %s" (Int.to_string i) ()
    with
    | (_ : Nothing.t) -> .)
;;

(* [i64] conversions *)

external to_i64 : t -> I64.t @@ portable = "%int64#_of_int8#"

let[@inline] to_i64 t =
  let open I64.O in
  to_i64 t land ((I64.one lsl size) - I64.one)
;;

external of_i64_trunc : I64.t -> t @@ portable = "%int8#_of_int64#"

let[@inline] of_i64_exn i =
  let open I64.O in
  if i >= min_value_i64 && i <= max_value_i64
  then of_i64_trunc i
  else (
    match
      Printf.failwithf "U8.of_i64_exn got integer out of range: %s" (I64.to_string i) ()
    with
    | (_ : Nothing.t) -> .)
;;

(* [i8] conversions *)

external of_i8_wrapping : int8# -> t @@ portable = "%identity"

let _ = of_i8_wrapping

external to_i8_wrapping : t -> int8# @@ portable = "%identity"

let _ = to_i8_wrapping

(* derivers *)

[%%template
[@@@mode.default l = (global, local)]

external compare : t @ l -> t @ l -> int @@ portable = "%int8#_unsigned_compare"
external equal : t @ l -> t @ l -> bool @@ portable = "%int8#_equal"]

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

include U8_0.Constants
include U8_0.Never_overflows

module O = struct
  include U8_0.O.Never_overflows
end

module Wrapping = struct
  type nonrec t = t

  include U8_0.Constants
  include U8_0.May_overflow_past_max_int
  include U8_0.May_overflow_past_min_int
  include U8_0.Never_overflows

  module O = struct
    include U8_0.O.May_overflow_past_max_int
    include U8_0.O.May_overflow_past_min_int
    include U8_0.O.Never_overflows
  end
end

module Checked =
  Int_helpers.Unsigned.Make_checked [@kind bits8]
    (Wrapping)
    (struct
      type double = U16_0.t

      include U16_0

      let of_single x = bit_and (of_i16 #0x00FFS) (of_i16 (I16_0.of_i8 (U8_0.to_i8 x)))
      let to_single x = U8_0.of_i8 (I8_0.of_i16 (U16_0.to_i16 x))

      let to_single_exn x =
        (Int_helpers.to_single_exn [@kind bits8]) ~equal ~of_single ~to_single x
      ;;
    end)

module For_testing = struct
  include U8_0.Conversions
end

(* [char] conversions *)

let[@inline] to_char t = Char.unsafe_of_int (to_int t)
let[@inline] of_char c = of_int_trunc (Char.to_int c)
