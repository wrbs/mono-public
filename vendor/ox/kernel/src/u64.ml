open! Base

type t = uint64_u

external unsigned_compare : t -> t -> int @@ portable = "%int64#_unsigned_compare"
external format : string -> int64 -> string @@ portable = "caml_int64_format"
external of_i64_wrapping : int64_u -> t @@ portable = "%identity"
external to_i64_wrapping : t -> int64_u @@ portable = "%identity"

let to_string t = format "%u" (I64.box (to_i64_wrapping t))

[%%template
[@@@mode.default l = (global, local)]

let[@inline] equal x y = I64.equal (to_i64_wrapping x) (to_i64_wrapping y)
let compare = unsigned_compare]

let[@inline] globalize t = t

let[@inline] of_int_exn i =
  if i >= 0
  then of_i64_wrapping (I64.of_int i)
  else (
    match Printf.failwithf "U64.of_int_exn got integer out of range: %d" i () with
    | (_ : Nothing.t) -> .)
;;

let int_max_value = of_int_exn Int.max_value

let[@inline] to_int_exn t =
  if compare t int_max_value <= 0
  then I64.to_int_exn (to_i64_wrapping t)
  else (
    match Printf.failwithf "U64.to_int_exn got u64 out of range: %s" (to_string t) () with
    | (_ : Nothing.t) -> .)
;;

let sexp_of_t t : Sexp.t = Atom (to_string t)

(* constants *)

let zero = of_i64_wrapping #0L
let one = of_i64_wrapping #1L
let min_value = of_i64_wrapping #0L
let max_value = of_i64_wrapping (-#1L)
let num_bits = of_i64_wrapping #64L

include struct
  open Base_quickcheck

  let quickcheck_generator =
    (Generator.Via_thunk.map [@mode portable]) Generator.int64 ~f:(fun f () ->
      of_i64_wrapping (I64.unbox (f ())))
  ;;

  let quickcheck_observer =
    (Observer.Via_thunk.unmap [@mode portable]) Observer.int64 ~f:(fun f () ->
      I64.box (to_i64_wrapping (f ())))
  ;;

  let quickcheck_shrinker =
    (Shrinker.Via_thunk.map [@mode portable])
      Shrinker.int64
      ~f:(fun f () -> of_i64_wrapping (I64.unbox (f ())))
      ~f_inverse:(fun f () -> I64.box (to_i64_wrapping (f ())))
  ;;
end
