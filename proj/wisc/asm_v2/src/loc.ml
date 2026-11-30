open! Core

let hide_in_sexp = ref false

type 'a t = 'a * loc:Location.t [@@deriving compare, equal]

let value ((x, ~loc:_) : _ t) = x
let loc ((_, ~loc) : _ t) = loc

let sexp_of_t sexp_of_a (x, ~loc) =
  match !hide_in_sexp with
  | true -> [%sexp (x : a)]
  | false -> [%sexp [ (x : a); (loc : Location.t) ]]
;;

let with_hide_in_sexp f =
  match !hide_in_sexp with
  | true -> f ()
  | false ->
    hide_in_sexp := true;
    protect ~f ~finally:(fun () -> hide_in_sexp := false)
;;

let create x ~loc = x, ~loc
let map (x, ~loc) ~f = f x, ~loc
let both (a, ~loc:loc_a) (b, ~loc:loc_b) = (a, b), ~loc:(Location.join loc_a loc_b)

let bind (x, ~loc) ~f =
  let y, ~loc:loc' = f x in
  y, ~loc:(Location.join loc loc')
;;

module Let_syntax = struct
  module Let_syntax = struct
    let map = map
    let both = both
    let bind = bind
  end
end
