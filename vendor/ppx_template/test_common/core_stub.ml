open! Stdppx
open Basement.Primitives

module Float_u = struct
  type t = float#

  external of_float : (float[@local_opt]) -> (t[@unboxed]) = "%unbox_float"
  external to_float : (t[@unboxed]) -> (float[@local_opt]) = "%box_float"

  let[@inline] [@zero_alloc strict] neg t : t = of_float (Stdlib.Float.neg (to_float t))
  let[@inline] [@zero_alloc strict] ( - ) t1 t2 : t = of_float (to_float t1 -. to_float t2)
end

module Int32_u = struct
  type t = Int32_u.t

  external of_int32 : (int32[@local_opt]) -> (t[@unboxed]) = "%unbox_int32"
  external to_int32 : (t[@unboxed]) -> (int32[@local_opt]) = "%box_int32"

  external to_float
    :  int32 @ local
    -> float
    = "caml_int32_to_float" "caml_int32_to_float_unboxed"
  [@@unboxed] [@@noalloc]

  let[@inline] to_float t = to_float (to_int32 t)
end

module Int64_u = struct
  type t = Int64_u.t

  external of_int64 : (int64[@local_opt]) -> (t[@unboxed]) = "%unbox_int64"
  external to_int64 : (t[@unboxed]) -> (int64[@local_opt]) = "%box_int64"

  external to_float
    :  int64 @ local
    -> float
    = "caml_int64_to_float" "caml_int64_to_float_unboxed"
  [@@unboxed] [@@noalloc]

  let[@inline] to_float t = to_float (to_int64 t) |> Float_u.of_float
end

module Bool = struct
  external select
    : 'a.
    bool -> ('a[@local_opt]) -> ('a[@local_opt]) -> ('a[@local_opt])
    = "caml_csel_value"
end

let print_s sexp = sexp |> Sexp.to_string |> print_endline

module Fn = struct
  let id x = x
end

module Generate = struct
  let float () =
    let bound =
      if Random.bool () then Stdlib.Float.max_float else Stdlib.Float.min_float
    in
    Random.float bound
  ;;

  let int32 () = Random.int32_in_range ~min:Int32.min_int ~max:Int32.max_int
  let int64 () = Random.int64_in_range ~min:Int64.min_int ~max:Int64.max_int
  let tuple gen_x gen_y () = gen_x (), gen_y ()
  let list gen_elt = List.init ~len:1_000 ~f:(fun (_ : int) -> gen_elt ())
end

module Subatomic = struct
  open Basement.Subatomic

  type nonrec 'a t = 'a t

  let get = get
  let incr t = set t (get t + 1)
  let incr__sync = Shared.incr
  let decr t = set t (get t - 1)
  let decr__sync = Shared.decr
end

module Array = struct
  type 'a t = 'a array

  let init = Stdppx.Array.init
  let append = Stdppx.Array.append

  external length : 'a t @ contended -> int = "%array_length"

  let get = Stdppx.Array.get

  external get__shared : 'a t @ shared -> int -> 'a = "%array_safe_get"
end
