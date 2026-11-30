(** Implementation of a directed acyclic graph which gives the guarantee that the
    underlying graph is well-formed and acyclic. *)

open! Core
open Async_kernel
module Node_id : Identifiable.S

module Edge : sig
  type 'edge t [@@deriving compare ~localize, sexp_of]

  val create : contents:'edge -> parent:Node_id.t -> child:Node_id.t -> 'edge t
  val contents : 'edge t -> 'edge
  val parent : 'edge t -> Node_id.t
  val child : 'edge t -> Node_id.t
end

module Node : sig
  type ('node, 'edge) t [@@deriving compare ~localize, sexp_of]

  val contents : ('node, _) t -> 'node
  val node_id : (_, _) t -> Node_id.t
  val parents : ('node, 'edge) t -> 'edge Edge.t Node_id.Map.t
  val children : ('node, 'edge) t -> 'edge Edge.t Node_id.Map.t
end

type ('node, 'edge) t [@@deriving compare ~localize, sexp_of]

val create_exn : nodes:'node Node_id.Map.t -> edges:'edge Edge.t list -> ('node, 'edge) t
val get_sources : ('node, 'edge) t -> ('node, 'edge) Node.t list
val get_sinks : ('node, 'edge) t -> ('node, 'edge) Node.t list
val get_node : node_id:Node_id.t -> ('node, 'edge) t -> ('node, 'edge) Node.t option
val get_node_exn : node_id:Node_id.t -> ('node, 'edge) t -> ('node, 'edge) Node.t
val get_nodes_by_id : ('node, 'edge) t -> ('node, 'edge) Node.t Node_id.Map.t

val get_nodes
  :  ?sort:[ `In_order | `Reverse ]
  -> ('node, 'edge) t
  -> ('node, 'edge) Node.t list

val get_edges : ?sort:[ `In_order | `Reverse ] -> ('node, 'edge) t -> 'edge Edge.t list

val map
  :  f_node:(('node, 'edge) Node.t -> 'new_node_contents)
  -> f_edge:('edge Edge.t -> 'new_edge_contents)
  -> ?order:[ `In_order | `Reverse ]
  -> ('node, 'edge) t
  -> ('new_node_contents, 'new_edge_contents) t

(** Create a new dag consisting of all edges and nodes that reach [node_id], including
    [node_id] itself. Raises if [node_id] does not exist in the graph. *)
val ancestors_graph_exn : node_id:Node_id.t -> ('node, 'edge) t -> ('node, 'edge) t

(** Create a new dag consisting of all edges and nodes that [node_id] can reach, including
    [node_id] itself. Raises if [node_id] does not exist in the graph. *)
val descendants_graph_exn : node_id:Node_id.t -> ('node, 'edge) t -> ('node, 'edge) t

(** Returns the set of all ancestor node IDs that can reach [node_id]. If [include_self]
    is true (default: false), includes [node_id] in the result. Raises if [node_id] does
    not exist in the graph. *)
val ancestors_exn
  :  ?include_self:bool
  -> node_id:Node_id.t
  -> ('node, 'edge) t
  -> Node_id.Set.t

(** Returns the set of all descendant node IDs that [node_id] can reach. If [include_self]
    is true (default: false), includes [node_id] in the result. Raises if [node_id] does
    not exist in the graph. *)
val descendants_exn
  :  ?include_self:bool
  -> node_id:Node_id.t
  -> ('node, 'edge) t
  -> Node_id.Set.t

(** A more restrictive (users are not allowed to see the structure of the graph) special
    case of [map] that is more performant. *)
val map_node_contents : ('node, 'edge) t -> f:('node -> 'new_node) -> ('new_node, 'edge) t

(** Prunes [edge] from the graph if [f edge = true]. Prunes all nodes and edges
    [`Downstream] or [`Upstream] of the pruned edges if all of their upstream of
    downstream components, respectively, were pruned. *)
val prune_edges
  :  prune:[ `Downstream | `Upstream ]
  -> f:('edge Edge.t -> bool Deferred.t)
  -> ('node, 'edge) t
  -> ('node, 'edge) t Deferred.t

module Traversal : sig
  (** Iterates through each node of the graph in topological order if [order] =
      [`In_order] and reverse topological order if [order] = [`Reverse], applying [f node]
      sequentially. For nodes with equal rank in the topological ordering, the next node
      is chosen arbitrarily. *)
  val iter
    :  order:[ `In_order | `Reverse ]
    -> f:(('node, 'edge) Node.t -> unit)
    -> ('node, 'edge) t
    -> unit

  module Deferred : sig
    (** See [Traversal.iter]. The key difference in [Deferred.iter] is that nodes with
        equal rank in the topological ordering are run in parallel. *)
    val iter
      :  order:[ `In_order | `Reverse ]
      -> how:Monad_sequence.how
      -> f:(('node, 'edge) Node.t -> unit Deferred.t)
      -> ('node, 'edge) t
      -> unit Deferred.t

    module Or_error : sig
      (** See [Deferred.Traversal.iter]

          Returns [unit Or_error.t list] such that the output list has one element per
          node with out-degree 0 (sink nodes). For each sink node [x], the associated
          output element is an [Error.t] iff there exists a node [y] on a path from a node
          with in-degree 0 (source node) to [x] such that [f y] fails. A path towards a
          specific sink node could succeed or fail independent of other traversals; this
          function will call [f] on a node iff calling [f] on all of its parents
          succeeded. *)
      val iter
        :  order:[ `In_order | `Reverse ]
        -> how:Monad_sequence.how
        -> f:(('node, 'edge) Node.t -> unit Deferred.Or_error.t)
        -> ?tag_error_with_node_id:bool
        -> ('node, 'edge) t
        -> unit Or_error.t list Deferred.t
    end
  end
end

module Cluster_result : sig
  type nonrec ('node, 'edge) t =
    | Ok of (('node, 'edge) t, 'edge Edge.t list) t
    | Graph_is_cyclic_after_clustering of Error.t
    | Invalid_grouping_function of Error.t
end

(** A cluster is defined via a boolean grouping function f on edges. Namely, a set of
    nodes S forms a cluster if and only if:

    1. For any two nodes v, v' in S, if there is an edge from v to v' then f (v, v') is
       true.
    2. For any two nodes v in S and v' not in S, if there is an edge from v to v' then f
       (v, v') is false.
    3. The subgraph induced by S is weakly connected. *)
module Cluster : sig
  (** Returns a new graph where the nodes are subgraphs induced by clusters (as per the
      above definition using the function [group_nodes]) forming a partition on the input
      graph if successful. If unsuccessful, an error is returned; error modes include:

      1. No valid clustering exists. For example, consider the graph A -> B -> C with an
         additional edge from A -> C. Let group_nodes be false for input (A,C) but true
         for all other inputs. [{A, B, C}] should all be a part of the same cluster while
         A and C should be in different clusters which is not possible

      2. The resulting "clustered graph" is cyclic. For example, consider the graph A -> B
         <- C with an additional edge from A -> C. Let group_nodes be false for inputs
         (A,C) and (C,B) but true otherwise. A valid clustering would be [{A, B}] and
         [{C}]. However, the resulting graph has a cycle since there is an edge from A ->
         C and from C -> B. *)
  val group_adjacent_nodes
    :  group_nodes:
         (parent:('node, 'edge) Node.t
          -> child:('node, 'edge) Node.t
          -> edge:'edge Edge.t
          -> bool)
    -> ('node, 'edge) t
    -> ('node, 'edge) Cluster_result.t
end

module Stable : sig
  module Edge : sig
    module V1 : sig
      type 'edge t = 'edge Edge.t
      [@@deriving bin_io, compare ~localize, sexp, stable_witness]
    end
  end

  module Node_id : sig
    module V1 :
      Stable_with_witness
      with type t = Node_id.t
       and type comparator_witness = Node_id.comparator_witness
  end

  module Node : sig
    module V1 : sig
      type ('node, 'edge) t = ('node, 'edge) Node.t
      [@@deriving bin_io, compare ~localize, sexp, stable_witness]
    end
  end

  module V1 : sig
    type nonrec ('node, 'edge) t = ('node, 'edge) t
    [@@deriving bin_io, compare ~localize, sexp, stable_witness]
  end
end
