open! Base

type t = unit#

let box (_ : t) = ()

external unbox : unit -> t @@ stateless = "%unbox_unit"

[%%template
[@@@mode.default l = (global, local)]

let compare x y = (compare_unit [@mode l]) (box x) (box y)
let equal x y = (equal_unit [@mode l]) (box x) (box y)]

let[@inline] globalize t = t

let%template[@alloc a = (heap, stack)] sexp_of_t t =
  (sexp_of_unit [@alloc a]) (box t) [@exclave_if_stack a]
;;

let t_of_sexp s = unbox (unit_of_sexp s)

include struct
  open Base_quickcheck

  let%template quickcheck_generator =
    (Generator.Via_thunk.map [@mode portable]) Generator.unit ~f:(fun f () ->
      unbox (f ()))
  ;;

  let%template quickcheck_observer =
    (Observer.Via_thunk.unmap [@mode portable]) Observer.unit ~f:(fun f () -> box (f ()))
  ;;

  let quickcheck_shrinker = Shrinker.atomic
end
