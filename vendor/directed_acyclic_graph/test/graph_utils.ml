open! Core
open Async_kernel

let create_graph_impl ~nodes ~edges =
  let nodes =
    nodes
    |> List.map ~f:(fun str ->
      Directed_acyclic_graph.Node_id.of_string str, String.length str)
    |> Directed_acyclic_graph.Node_id.Map.of_alist_exn
  in
  let edges =
    List.map edges ~f:(fun (parent_str, child_str, contents) ->
      let parent = Directed_acyclic_graph.Node_id.of_string parent_str in
      let child = Directed_acyclic_graph.Node_id.of_string child_str in
      Directed_acyclic_graph.Edge.create ~contents ~parent ~child)
  in
  Directed_acyclic_graph.create_exn ~nodes ~edges
;;

let create_graph ~nodes ~edges =
  let edges =
    List.map edges ~f:(fun (parent_str, child_str) ->
      let contents = [%string "%{parent_str} -> %{child_str}"] in
      parent_str, child_str, contents)
  in
  create_graph_impl ~nodes ~edges
;;

let create_graph' ~nodes ~edges =
  let edges =
    List.map edges ~f:(fun ((parent_str, child_str), contents) ->
      parent_str, child_str, contents)
  in
  create_graph_impl ~nodes ~edges
;;

let print_graph graph =
  graph |> Directed_acyclic_graph.sexp_of_t Int.sexp_of_t String.sexp_of_t |> print_s
;;

let print_clustered_graph graph =
  graph
  |> Directed_acyclic_graph.sexp_of_t
       (Directed_acyclic_graph.sexp_of_t Int.sexp_of_t Bool.sexp_of_t)
       (List.sexp_of_t (Directed_acyclic_graph.Edge.sexp_of_t Bool.sexp_of_t))
  |> print_s
;;

let print_nodes nodes =
  let node_ids = List.map nodes ~f:Directed_acyclic_graph.Node.node_id in
  print_s [%message "" ~_:(node_ids : Directed_acyclic_graph.Node_id.t list)]
;;

let ( => ) a b = a, b

module Prune_edge = struct
  type ('parent, 'child) t = ('parent * 'child) * bool

  let ( =/> ) parent child = parent => child, true
  let ( => ) parent child = parent => child, false

  let create_and_prune_graph ~prune ~nodes ~edges:edges_and_prunes =
    let edges = List.map edges_and_prunes ~f:fst in
    let f edge =
      let parent =
        Directed_acyclic_graph.Edge.parent edge
        |> Directed_acyclic_graph.Node_id.to_string
      in
      let child =
        Directed_acyclic_graph.Edge.child edge |> Directed_acyclic_graph.Node_id.to_string
      in
      List.Assoc.find_exn
        edges_and_prunes
        (parent, child)
        ~equal:[%equal: string * string]
      |> return
    in
    create_graph ~nodes ~edges |> Directed_acyclic_graph.prune_edges ~prune ~f
  ;;
end
