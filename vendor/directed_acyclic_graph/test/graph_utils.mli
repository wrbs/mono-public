(** Helpers for constructing and printing graphs in tests. *)

open! Core
open Async_kernel

val create_graph
  :  nodes:string list
  -> edges:(string * string) list
  -> (int, string) Directed_acyclic_graph.t

val create_graph'
  :  nodes:string list
  -> edges:((string * string) * 'edge) list
  -> (int, 'edge) Directed_acyclic_graph.t

val print_graph : (int, string) Directed_acyclic_graph.t -> unit

val print_clustered_graph
  :  ( (int, bool) Directed_acyclic_graph.t
       , bool Directed_acyclic_graph.Edge.t list )
       Directed_acyclic_graph.t
  -> unit

val print_nodes : ('node, 'edge) Directed_acyclic_graph.Node.t list -> unit

(* NOTE: Creates an infix operator that denotes directional edges. *)
val ( => ) : 'parent -> 'child -> 'parent * 'child

module Prune_edge : sig
  (** Module meant to be opened to easily create and prune graphs. *)

  type ('parent, 'child) t

  (** Denotes regular edge *)
  val ( => ) : 'parent -> 'child -> ('parent, 'child) t

  (** Denotes edge to be pruned *)
  val ( =/> ) : 'parent -> 'child -> ('parent, 'child) t

  val create_and_prune_graph
    :  prune:[ `Upstream | `Downstream ]
    -> nodes:string list
    -> edges:(string, string) t list
    -> (int, string) Directed_acyclic_graph.t Deferred.t
end
