module Stable = struct
  open Core.Core_stable
  module Node_id = String

  module Edge = struct
    module V1 = struct
      type 'edge t =
        { contents : 'edge
        ; parent : Node_id.V1.t
        ; child : Node_id.V1.t
        }
      [@@deriving bin_io, compare ~localize, sexp, stable_witness]

      let%expect_test _ =
        print_endline [%bin_digest: unit t];
        [%expect {| d5d4fc290d16156c297bd87089c94411 |}]
      ;;
    end
  end

  module Node = struct
    module V1 = struct
      type ('node, 'edge) t =
        { contents : 'node
        ; node_id : Node_id.V1.t
        ; parents : 'edge Edge.V1.t Node_id.V1.Map.t
        ; children : 'edge Edge.V1.t Node_id.V1.Map.t
        }
      [@@deriving bin_io, compare ~localize, sexp, stable_witness]

      let%expect_test _ =
        print_endline [%bin_digest: (unit, unit) t];
        [%expect {| e6b9c3ecae6fe29980a2b13f2f5b9666 |}]
      ;;
    end
  end

  module V1 = struct
    type ('node, 'edge) t = { nodes : ('node, 'edge) Node.V1.t Node_id.V1.Map.t }
    [@@deriving bin_io, compare ~localize, sexp, stable_witness]

    let%expect_test _ =
      print_endline [%bin_digest: (unit, unit) t];
      [%expect {| 36b9368d173648642c429d5a461f3678 |}]
    ;;
  end
end

open! Core
open Async_kernel
module Node_id = String

module Edge = struct
  type 'edge t = 'edge Stable.Edge.V1.t =
    { contents : 'edge
    ; parent : Node_id.t
    ; child : Node_id.t
    }
  [@@deriving compare ~localize, fields ~getters, sexp_of]

  let create ~contents ~parent ~child = { contents; parent; child }
end

module Node = struct
  type ('node, 'edge) t = ('node, 'edge) Stable.Node.V1.t =
    { contents : 'node
    ; node_id : Node_id.t
    ; parents : 'edge Edge.t Node_id.Map.t
    ; children : 'edge Edge.t Node_id.Map.t
    }
  [@@deriving compare ~localize, fields ~getters, sexp_of]
end

module T : sig
  type ('node, 'edge) t = ('node, 'edge) Stable.V1.t = private
    { nodes : ('node, 'edge) Node.t Node_id.Map.t }
  [@@deriving compare ~localize, sexp_of]

  val create_exn
    :  nodes:'node Node_id.Map.t
    -> edges:'edge Edge.t list
    -> ('node, 'edge) t

  val map_node_contents
    :  ('node, 'edge) t
    -> f:('node -> 'new_node)
    -> ('new_node, 'edge) t
end = struct
  type ('node, 'edge) t = ('node, 'edge) Stable.V1.t =
    { nodes : ('node, 'edge) Node.t Node_id.Map.t }
  [@@deriving compare ~localize, sexp_of]

  let extract_cycle_from_path ~path ~cycle_node_id =
    let node_index, (_ : Node_id.t) =
      path
      |> List.findi ~f:(fun (_ : int) node_id -> Node_id.equal node_id cycle_node_id)
      |> Option.value_exn
    in
    List.take path node_index
    |> List.cons cycle_node_id
    |> List.rev
    |> List.cons cycle_node_id
  ;;

  let raise_cycle_found_exn ~path ~cycle_node_id ~nodes =
    let cycle = extract_cycle_from_path ~path ~cycle_node_id in
    raise_s
      [%message
        "Attempted to create [Directed_acyclic_graph] but there was a cycle"
          (cycle : Node_id.t list)
          ~graph:({ nodes } : (_, _) t)]
  ;;

  let assert_acyclicity nodes =
    let visited = Node_id.Hash_set.create () in
    let rec check_for_back_edges seen path curr_node =
      let curr_node_id = Node.node_id curr_node in
      match Hash_set.mem visited curr_node_id with
      | true -> ()
      | false ->
        Hash_set.add visited curr_node_id;
        curr_node
        |> Node.children
        |> Map.keys
        |> List.map ~f:(Map.find_exn nodes)
        |> List.iter ~f:(fun node ->
          let node_id = Node.node_id node in
          match Set.mem seen node_id with
          | true -> raise_cycle_found_exn ~path ~cycle_node_id:node_id ~nodes
          | false ->
            let seen' = Set.add seen node_id in
            let path' = node_id :: path in
            check_for_back_edges seen' path' node)
    in
    (* NOTE: Checking from source nodes is not sufficient because there might not be any
       source nodes (for example, if the graph is a cycle graph) *)
    nodes
    |> Map.data
    |> List.iter ~f:(fun node ->
      let root_node_id = Node.node_id node in
      let path = [ root_node_id ] in
      let seen = Node_id.Set.of_list path in
      check_for_back_edges seen path node)
  ;;

  let create_exn ~(nodes : 'node Node_id.Map.t) ~(edges : 'edge Edge.t list) =
    let adj_nodes =
      Map.map nodes ~f:(fun _ ->
        `Parents (Node_id.Table.create ()), `Children (Node_id.Table.create ()))
    in
    List.iter edges ~f:(fun edge ->
      let _, `Children parent_children = edge |> Edge.parent |> Map.find_exn adj_nodes in
      let `Parents child_parents, _ = edge |> Edge.child |> Map.find_exn adj_nodes in
      Hashtbl.add_exn parent_children ~key:(Edge.child edge) ~data:edge;
      Hashtbl.add_exn child_parents ~key:(Edge.parent edge) ~data:edge);
    let nodes =
      Map.mapi nodes ~f:(fun ~key:node_id ~data:contents ->
        let `Parents parents, `Children children = Map.find_exn adj_nodes node_id in
        { Node.contents
        ; node_id
        ; parents = Node_id.Map.of_hashtbl_exn parents
        ; children = Node_id.Map.of_hashtbl_exn children
        })
    in
    assert_acyclicity nodes;
    { nodes }
  ;;

  let map_node_contents t ~f =
    { nodes = Map.map t.nodes ~f:(fun node -> { node with contents = f node.contents }) }
  ;;
end

include T

let get_nodes_by_id { nodes } = nodes

let get_sources { nodes } =
  nodes |> Map.data |> List.filter ~f:(fun node -> node |> Node.parents |> Map.is_empty)
;;

let get_sinks { nodes } =
  nodes |> Map.data |> List.filter ~f:(fun node -> node |> Node.children |> Map.is_empty)
;;

let get_node ~node_id { nodes } = Map.find nodes node_id
let get_node_exn ~node_id { nodes } = Map.find_exn nodes node_id

let get_nodes ?sort t =
  match sort with
  | None -> Map.data t.nodes
  | Some order ->
    let visited = Hash_set.create (module Node_id) in
    let ordered_nodes = Queue.create () in
    let rec loop node =
      let node_id = Node.node_id node in
      match Hash_set.mem visited node_id with
      | true -> ()
      | false ->
        Hash_set.add visited node_id;
        node
        |> Node.children
        |> Map.keys
        |> List.map ~f:(Map.find_exn t.nodes)
        |> List.iter ~f:loop;
        Queue.enqueue ordered_nodes node
    in
    t |> get_sources |> List.iter ~f:loop;
    let ordered_node_list = Queue.to_list ordered_nodes in
    (match order with
     | `Reverse -> ordered_node_list
     | `In_order -> List.rev ordered_node_list)
;;

let traverse_relatives
  ~(get_relatives : ('node, 'edge) Node.t -> 'edge Edge.t String.Map.t)
  ~(node_id : Node_id.t)
  (t : ('node, 'edge) t)
  : ('node, 'edge) t
  =
  let visited_nodes = Node_id.Table.create () in
  let collected_edges = Queue.create () in
  let rec collect current_node_id =
    match Hashtbl.mem visited_nodes current_node_id with
    | true -> ()
    | false ->
      let node = get_node_exn ~node_id:current_node_id t in
      Hashtbl.set visited_nodes ~key:current_node_id ~data:(Node.contents node);
      Map.iteri (get_relatives node) ~f:(fun ~key:relative_id ~data:edge ->
        Queue.enqueue collected_edges edge;
        collect relative_id)
  in
  collect node_id;
  let nodes = Hashtbl.to_alist visited_nodes |> Node_id.Map.of_alist_exn in
  let edges = Queue.to_list collected_edges in
  create_exn ~nodes ~edges
;;

let ancestors_graph_exn ~node_id t =
  traverse_relatives ~get_relatives:Node.parents ~node_id t
;;

let descendants_graph_exn ~node_id t =
  traverse_relatives ~get_relatives:Node.children ~node_id t
;;

let traverse_relative_ids
  ~(get_relatives : ('node, 'edge) Node.t -> 'edge Edge.t Node_id.Map.t)
  ~(node_id : Node_id.t)
  ~(include_self : bool)
  (t : ('node, 'edge) t)
  : Node_id.Set.t
  =
  let visited_nodes = Node_id.Hash_set.create () in
  let rec collect current_node_id =
    match Hash_set.mem visited_nodes current_node_id with
    | true -> ()
    | false ->
      Hash_set.add visited_nodes current_node_id;
      let node = get_node_exn ~node_id:current_node_id t in
      Map.iteri (get_relatives node) ~f:(fun ~key:relative_id ~data:_ ->
        collect relative_id)
  in
  collect node_id;
  let result_set = Hash_set.to_list visited_nodes |> Node_id.Set.of_list in
  match include_self with
  | true -> result_set
  | false -> Set.remove result_set node_id
;;

let ancestors_exn ?(include_self = false) ~node_id t =
  traverse_relative_ids ~get_relatives:Node.parents ~node_id ~include_self t
;;

let descendants_exn ?(include_self = false) ~node_id t =
  traverse_relative_ids ~get_relatives:Node.children ~node_id ~include_self t
;;

module Traversal = struct
  let iter ~order ~f t = t |> get_nodes ~sort:order |> List.iter ~f

  module Deferred = struct
    module Or_error = struct
      let mark_completed
        ~completed
        ~node_id
        ~tag_error_with_node_id
        (result : unit Or_error.t)
        =
        let completed_ivar = Hashtbl.find_or_add ~default:Ivar.create completed node_id in
        let result =
          match tag_error_with_node_id with
          | false -> result
          | true -> Or_error.tag ~tag:node_id result
        in
        Ivar.fill_exn completed_ivar result;
        return result
      ;;

      let wait_for_all_prior_nodes ~prior_node_ids ~completed =
        Map.to_sequence prior_node_ids
        |> Sequence.fold_m
             ~init:(Ok ())
             ~bind:Deferred.bind
             ~return
             ~f:(fun acc (prior_node_id, _) ->
               let%map this_result =
                 Hashtbl.find_or_add ~default:Ivar.create completed prior_node_id
                 |> Ivar.read
               in
               match this_result, acc with
               | Ok (), _ -> acc
               | Error error, Ok () -> Error [ error ]
               | Error new_error, Error errors -> Error (new_error :: errors))
        |> Deferred.Result.map_error ~f:Error.of_list
      ;;

      let filter_results_by_finishing_nodes ~order ~results t =
        let finishing_node_ids =
          let finishing_nodes =
            match order with
            | `In_order -> get_sinks t
            | `Reverse -> get_sources t
          in
          finishing_nodes |> List.map ~f:Node.node_id |> Set.of_list (module Node_id)
        in
        List.filter_map results ~f:(fun (node_id, result) ->
          match Set.mem finishing_node_ids node_id with
          | false -> None
          | true -> Some result)
      ;;

      let iter ~order ~how ~f ?(tag_error_with_node_id = false) t =
        let ordered_nodes = get_nodes ~sort:order t in
        let get_prior_nodes =
          match order with
          | `In_order -> Node.parents
          | `Reverse -> Node.children
        in
        let completed = Hashtbl.create (module Node_id) in
        let%bind results =
          Deferred.List.map ~how ordered_nodes ~f:(fun node ->
            let node_id = Node.node_id node in
            let prior_node_ids = get_prior_nodes node in
            let%bind result =
              let%bind.Deferred.Or_error () =
                wait_for_all_prior_nodes ~prior_node_ids ~completed
              in
              f node
            in
            let%bind marked_result =
              mark_completed ~completed ~node_id ~tag_error_with_node_id result
            in
            return (node_id, marked_result))
        in
        (* NOTE: We only want to show results for finishing nodes, since errors will
           propagate to these nodes automatically *)
        t |> filter_results_by_finishing_nodes ~order ~results |> return
      ;;
    end

    let iter ~order ~how ~f t =
      let f node = f node >>| Core.Or_error.return in
      t |> Or_error.iter ~how ~order ~f >>| List.iter ~f:ok_exn
    ;;
  end
end

let get_edges_internal nodes =
  List.concat_map nodes ~f:(fun node -> node |> Node.children |> Map.data)
;;

let get_edges ?sort t = get_nodes ?sort t |> get_edges_internal

let map ~f_node ~f_edge ?order t =
  let current_nodes = get_nodes ?sort:order t in
  let mapped_nodes =
    List.fold current_nodes ~init:Node_id.Map.empty ~f:(fun node_map node ->
      Map.add_exn node_map ~key:node.node_id ~data:(f_node node))
  in
  let mapped_edges =
    current_nodes
    |> get_edges_internal
    |> List.map ~f:(fun edge -> { edge with contents = f_edge edge })
  in
  create_exn ~nodes:mapped_nodes ~edges:mapped_edges
;;

module Edge_key = struct
  module T = struct
    type t =
      { parent : Node_id.t
      ; child : Node_id.t
      }
    [@@deriving compare ~localize, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)

  let of_edge ({ parent; child; _ } : _ Edge.t) = { parent; child }
end

let prune_edges ~prune ~f t =
  let sort, children_or_parents =
    match prune with
    | `Downstream -> `In_order, Node.parents
    | `Upstream -> `Reverse, Node.children
  in
  let current_nodes = get_nodes ~sort t in
  let edges_pruned =
    current_nodes
    |> get_edges_internal
    |> List.map ~f:(fun edge -> Edge_key.of_edge edge, lazy (f edge))
    |> Edge_key.Map.of_alist_exn
  in
  let edge_pruned edge =
    edge |> Edge_key.of_edge |> Map.find_exn edges_pruned |> Lazy.force
  in
  let%bind nodes, edges =
    Deferred.List.fold
      current_nodes
      ~init:(Node_id.Map.empty, [])
      ~f:(fun (nodes, edges) node ->
        let edges_before_node = children_or_parents node in
        let%map edges_before_node_pruned =
          Deferred.Map.filteri
            ~how:`Parallel
            edges_before_node
            ~f:(fun ~key:child_or_parent ~data:edge ->
              let%map prune_edge = edge_pruned edge in
              (not prune_edge) && Map.mem nodes child_or_parent)
        in
        let prune_node =
          (not (Map.is_empty edges_before_node)) && Map.is_empty edges_before_node_pruned
        in
        match prune_node with
        | false ->
          ( Map.add_exn nodes ~key:node.node_id ~data:node.contents
          , Map.data edges_before_node_pruned @ edges )
        | true -> nodes, edges)
  in
  return (create_exn ~nodes ~edges)
;;

module Cluster_result = struct
  type nonrec ('node, 'edge) t =
    | Ok of (('node, 'edge) t, 'edge Edge.t list) t
    | Graph_is_cyclic_after_clustering of Error.t
    | Invalid_grouping_function of Error.t
end

module Cluster = struct
  let get_all_adjacent_nodes node =
    let parents = Node.parents node in
    let children = Node.children node in
    Map.merge parents children ~f:(fun ~key:adjacent_node_id exists_in ->
      match exists_in with
      | `Left connection_edge | `Right connection_edge -> Some connection_edge
      | `Both _ ->
        raise_s
          [%message
            "A parent and child of a given node had the same node id. Each node must \
             have a unique id and a node cannot be listed as both a parent and child of \
             another node as this creates a cycle which isn't allowed."
              ~node:(Node.node_id node : Node_id.t)
              ~listed_parent:(adjacent_node_id : Node_id.t)
              ~listed_child:(adjacent_node_id : Node_id.t)])
  ;;

  let assign_group_id_to_node
    ~current_node
    ~assigned_group_id
    ~group_assignment
    ~node_to_group_id
    ~group_count
    =
    let current_node_id = Node.node_id current_node in
    match group_assignment, assigned_group_id with
    | `Same group_id, Some group_id' ->
      (match group_id = group_id' with
       | false ->
         (* NOTE: This case should not happen, hence we raise *)
         raise_s
           [%message
             "No valid clustering exists: current node was already assigned a group id \
              that was not the same as the group id that was expected"
               ~expected_group_id:(group_id : int)
               ~assigned_group_id:(group_id' : int)
               (current_node : (_, _) Node.t)]
       | true -> `Ok ())
    | `Different group_id, Some group_id' ->
      (match group_id = group_id' with
       | true ->
         `Invalid_grouping_function
           (Error.create_s
              [%message
                "No valid clustering exists: current node was already assigned a group \
                 id that was the same as the group_id of a node that it should not be \
                 grouped with"
                  ~assigned_group_id:(group_id' : int)
                  (current_node : (_, _) Node.t)])
       | false -> `Ok ())
    | `Source, Some _group_id -> `Ok ()
    | `Same group_id, None ->
      `Ok (Hashtbl.add_exn node_to_group_id ~key:current_node_id ~data:group_id)
    | `Different _, None | `Source, None ->
      Hashtbl.add_exn node_to_group_id ~key:current_node_id ~data:!group_count;
      `Ok (incr group_count)
  ;;

  let group_all_reachable_nodes
    ~group_f
    ~(node_to_group_id : Int.t Node_id.Table.t)
    ~node_dequeue
    t
    =
    let group_count = ref 0 in
    let rec loop () =
      match Deque.dequeue_front node_dequeue with
      | None -> `Ok ()
      | Some (current_node, group_assignment) ->
        let current_node_id = Node.node_id current_node in
        let assigned_group_id = Hashtbl.find node_to_group_id current_node_id in
        let assignment_result =
          assign_group_id_to_node
            ~current_node
            ~assigned_group_id
            ~group_assignment
            ~node_to_group_id
            ~group_count
        in
        (match assignment_result with
         | `Ok () ->
           (match assigned_group_id with
            | Some _group_id ->
              (* NOTE: If the current node already has an assigned group id, that means it
                 has already been visited. Do not recursively visit adjacent nodes *)
              loop ()
            | None ->
              let group_id = Hashtbl.find_exn node_to_group_id current_node_id in
              let in_group, out_group =
                current_node
                |> get_all_adjacent_nodes
                |> Map.partition_tf ~f:(fun edge ->
                  let parent = get_node_exn ~node_id:(Edge.parent edge) t in
                  let child = get_node_exn ~node_id:(Edge.child edge) t in
                  group_f ~parent ~child ~edge)
              in
              (* NOTE: Process all weakly connected nodes first to avoid assigning two
                 different group ids to the same cluster. For example, consider the graph
                 A -> B (true), A -> C (false), C -> B (false). If we process these in the
                 order: A (new group_id), C (new group_id), B (new group_id), then B will
                 get a different group_id than A which is invalid. *)
              Map.iter_keys in_group ~f:(fun node_id ->
                (get_node_exn t ~node_id, `Same group_id)
                |> Deque.enqueue_front node_dequeue);
              Map.iter_keys out_group ~f:(fun node_id ->
                (get_node_exn t ~node_id, `Different group_id)
                |> Deque.enqueue_back node_dequeue);
              loop ())
         | error -> error)
    in
    loop ()
  ;;

  let cluster_node_groups ~node_to_group_id t =
    let group_id_to_nodes =
      Hashtbl.fold
        node_to_group_id
        ~init:Int.Map.empty
        ~f:(fun ~key:node_id ~data:group_id grouped_nodes ->
          Map.update grouped_nodes group_id ~f:(function
            | Some group -> Set.add group node_id
            | None -> Node_id.Set.singleton node_id))
    in
    let cluster_id group_id = Node_id.of_string [%string "Cluster %{group_id#Int}"] in
    let intercluster_edges = ref [] in
    let process_cluster_nodes node_ids group_id =
      let intracluster_edges = ref [] in
      let trim_intercluster_edges node_id =
        let node = get_node_exn ~node_id t in
        Map.iteri node.parents ~f:(fun ~key:parent_node_id ~data:edge ->
          match Set.mem node_ids parent_node_id with
          | true -> intracluster_edges := edge :: !intracluster_edges
          | false ->
            let parent =
              parent_node_id |> Hashtbl.find_exn node_to_group_id |> cluster_id
            in
            let child = cluster_id group_id in
            intercluster_edges
            := { Edge.contents = edge; parent; child } :: !intercluster_edges);
        node_id, node.contents
      in
      let nodes =
        Set.to_list node_ids
        |> List.map ~f:trim_intercluster_edges
        |> Node_id.Map.of_alist_exn
      in
      let edges = !intracluster_edges in
      (* NOTE: Any subgraph of a DAG is a DAG so this shouldn't raise *)
      create_exn ~nodes ~edges
    in
    let subgraphs =
      group_id_to_nodes
      |> Map.to_alist
      |> List.map ~f:(fun (group_id, node_ids) ->
        cluster_id group_id, process_cluster_nodes node_ids group_id)
      |> Node_id.Map.of_alist_exn
    in
    let graph_result =
      Or_error.try_with (fun () ->
        create_exn
          ~nodes:subgraphs
          ~edges:
            (!intercluster_edges
             |> List.sort_and_group ~compare:(Edge.compare (fun _ _ -> 0))
             |> List.map ~f:(fun edges ->
               let ({ parent; child; _ } : _ Edge.t) = List.hd_exn edges in
               { Edge.contents = List.map ~f:Edge.contents edges; parent; child })))
    in
    match graph_result with
    | Ok graph -> Cluster_result.Ok graph
    | Error error -> Graph_is_cyclic_after_clustering error
  ;;

  let group_adjacent_nodes ~group_nodes:group_f t =
    let node_to_group_id = Node_id.Table.create () in
    let node_dequeue =
      let dequeue = Deque.create () in
      get_sources t
      |> List.map ~f:(fun node -> node, `Source)
      |> List.iter ~f:(Deque.enqueue_back dequeue);
      dequeue
    in
    let group_result =
      group_all_reachable_nodes ~group_f ~node_to_group_id ~node_dequeue t
    in
    match group_result with
    | `Ok () -> cluster_node_groups ~node_to_group_id t
    | `Invalid_grouping_function error -> Cluster_result.Invalid_grouping_function error
  ;;
end
