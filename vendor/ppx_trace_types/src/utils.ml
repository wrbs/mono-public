open Base
open Import

(* Some things will be unsupported for the foreseeable future (e.g., GADTs). *)

let unsupported ~loc what =
  Location.raise_errorf
    ~loc
    "%s"
    (String.concat [ "ppx_trace_types"; "unsupported"; what ] ~sep:": ")
;;

(* Variants with more constructors than this get a balanced [Serializer.either] tree. *)

let default_balance_threshold = 100

module Tree = struct
  type 'a t =
    | Leaf of 'a
    | Node of 'a t * 'a t
end

let tree_of_list list ~balance_threshold =
  (* Returns a balanced tree of the first [length] elements of [elems] and the remaining
     elements, so the whole thing is linear in [length]. *)
  let rec balanced_prefix ~length elems =
    match length, elems with
    | 0, _ -> #(Null, elems)
    | 1, x :: rest -> #(This (Tree.Leaf x), rest)
    | _, [] ->
      (* Unreachable: [elems] has at least [length] elements. *)
      #(Null, [])
    | _, _ :: _ ->
      let half = length / 2 in
      let #(left, rest) = balanced_prefix ~length:half elems in
      let #(right, rest) = balanced_prefix ~length:(length - half) rest in
      (match left, right with
       | This left, This right -> #(This (Tree.Node (left, right)), rest)
       | Null, _ | _, Null ->
         (* Unreachable: both halves of [length >= 2] are non-empty. *)
         #(Null, rest))
  in
  let left_nested = function
    | [] -> None
    | hd :: tl ->
      Some (List.fold tl ~init:(Tree.Leaf hd) ~f:(fun acc x -> Tree.Node (acc, Leaf x)))
  in
  let length = List.length list in
  if length > balance_threshold
  then (
    let #(tree, (_ : _ list)) = balanced_prefix ~length list in
    Or_null.to_option tree)
  else left_nested list
;;

let reduce ?(balance_threshold = default_balance_threshold) list ~f =
  let rec loop : _ Tree.t -> _ = function
    | Leaf x -> x
    | Node (left, right) -> f (loop left) (loop right)
  in
  Option.map (tree_of_list list ~balance_threshold) ~f:loop
;;

let to_either ?(balance_threshold = default_balance_threshold) expressions =
  match tree_of_list expressions ~balance_threshold with
  | None -> []
  | Some tree ->
    (* Wrap each leaf in the [Either] constructors naming its path from the root. *)
    let rec loop (tree : _ Tree.t) ~rev_path_to_leaf ~acc =
      match tree with
      | Leaf expression ->
        let wrapped =
          let loc = expression.pexp_loc in
          List.fold rev_path_to_leaf ~init:expression ~f:(fun acc direction ->
            match direction with
            | `First -> [%expr Base.Either.First [%e acc]]
            | `Second -> [%expr Base.Either.Second [%e acc]])
        in
        wrapped :: acc
      | Node (left, right) ->
        loop
          left
          ~rev_path_to_leaf:(`First :: rev_path_to_leaf)
          ~acc:(loop right ~rev_path_to_leaf:(`Second :: rev_path_to_leaf) ~acc)
    in
    loop tree ~rev_path_to_leaf:[] ~acc:[]
;;
