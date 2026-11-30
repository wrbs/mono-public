open! Base
open Numeric_types

type t = int16#

(*$
  Ox_kernel_cinaps.Int.generate
    ~module_name:"I16"
    ~size_bits:16
    ~literal_suffix:"S"
    Signed
    ~include_constants:false
*)
let size = 16
let min_value_i64 = I64.O.(-(#1L lsl Int.O.(size - 1)))
let max_value_i64 = I64.O.((#1L lsl Int.O.(size - 1)) - #1L)

(* [int] conversions *)

external to_int : t -> Int.t @@ portable = "%int_of_int16#"
external of_int_trunc : Int.t -> t @@ portable = "%int16#_of_int"

let[@inline] of_int_exn i =
  let open Int.O in
  if i >= I64.to_int_trunc min_value_i64 && i <= I64.to_int_trunc max_value_i64
  then of_int_trunc i
  else (
    match
      Printf.failwithf "I16.of_int_exn got integer out of range: %s" (Int.to_string i) ()
    with
    | (_ : Nothing.t) -> .)
;;

(* [i64] conversions *)

external to_i64 : t -> I64.t @@ portable = "%int64#_of_int16#"
external of_i64_trunc : I64.t -> t @@ portable = "%int16#_of_int64#"

let[@inline] of_i64_exn i =
  let open I64.O in
  if i >= min_value_i64 && i <= max_value_i64
  then of_i64_trunc i
  else (
    match
      Printf.failwithf "I16.of_i64_exn got integer out of range: %s" (I64.to_string i) ()
    with
    | (_ : Nothing.t) -> .)
;;

(* derivers *)

[%%template
[@@@mode.default l = (global, local)]

external compare : t @ l -> t @ l -> int @@ portable = "%int16#_compare"
external equal : t @ l -> t @ l -> bool @@ portable = "%int16#_equal"]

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
    (try Stdlib_stable.Int16_u.of_string atom with
     | exn -> of_sexp_error ("i16_of_sexp: " ^ Exn.to_string exn))
  | List _ -> of_sexp_error "i16_of_sexp: atom needed"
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

let[@inline] of_f64 t = I16_0.of_f64 t

external to_f64 : t -> f64 @@ portable = "%float#_of_int16#"

let _ = compare
let _ = equal

include I16_0.Constants
include I16_0.Never_overflows

(* Uses [I64.bswap16] since it is more performant than [%int16#_bswap] by avoiding any
   extra sign extensions. *)
let[@inline] bswap t = to_i64 t |> I64.bswap16 |> of_i64_trunc

module O = struct
  include I16_0.O.Never_overflows
end

module Wrapping = struct
  type nonrec t = t

  include I16_0.Constants
  include I16_0.May_overflow
  include I16_0.Never_overflows

  (* Uses [I64.bswap16] since it is more performant than [%int16#_bswap] by avoiding any
     extra sign extensions. *)
  let[@inline] bswap t = to_i64 t |> I64.bswap16 |> of_i64_trunc

  module O = struct
    include I16_0.O.May_overflow
    include I16_0.O.Never_overflows
  end
end

module Checked =
  Int_helpers.Signed.Make_checked [@kind bits16]
    (Wrapping)
    (struct
      type double = i32

      include I32_0

      let of_single = of_i16
      let to_single = to_i16

      let to_single_exn x =
        (Int_helpers.to_single_exn [@kind bits16]) ~equal ~of_single ~to_single x
      ;;
    end)

module For_testing = struct
  include I16_0.Conversions
end

let of_int = `prefer_of_int_trunc
let of_float = `prefer_of_f64
let to_float = `prefer_to_f64
let of_int16 = `prefer_unbox
let to_int16 = `prefer_box
