module Stable = struct
  open Core.Core_stable

  module V1 = struct
    type t = Key.Stable.V1.t list [@@deriving bin_io, hash, compare ~localize, sexp]

    let%expect_test _ =
      print_endline [%bin_digest: t];
      [%expect {| f78a660954b4e890acfb4b06d7443bbb |}]
    ;;
  end
end

open Core
module T = Stable.V1
include T

let for_all2 = List.for_all2
let empty () = []
let cons k t = k :: t
let is_empty = List.is_empty
let append = List.append

let rsplit2__slow t =
  match List.rev t with
  | [] -> None
  | child :: rev_parent -> Some (~parent:(List.rev rev_parent), child)
;;

let lsplit2 t =
  match t with
  | first :: rest -> Some (first, ~rest)
  | [] -> None
;;

let rev = List.rev

include Comparable.Make_plain [@modality portable] (T)

let empty_set () = Set.empty
let to_string (t : t) = String.concat ~sep:"." (List.map t ~f:(fun key -> key.name))
let sexp_of_t t = Sexp.Atom (to_string t)
let parent t = Option.map (List.tl (List.rev t)) ~f:List.rev
