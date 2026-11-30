open! Base
open! Portable

module Definitions = struct
  module type Node = sig @@ portable
    type t : value mod contended portable

    (** The correctness of the stack depends on all operations in this signature being
        implemented as atomic operations (e.g. via [Atomic] or [Atomic.Loc], as in the
        example). The stack's correctness depends on this. *)

    (** Atomically get the next element of the stack after this one.

        Should return [Null] unless [set_next] has been called, in which case it should
        return the last argument to [set_next] *)
    val get_next : t -> t or_null

    (** Atomically set the next element of the stack after this one *)
    val set_next : t -> t or_null -> unit

    (** Atomically increment the count of in-flight [pop] operations that may still read
        this node's [next] pointer.

        This and [decr_pop_refcount] must be atomic read-modify-write operations (e.g.
        [Atomic.Loc.add]), not separate reads and writes. *)
    val incr_pop_refcount : t -> unit

    (** Atomically decrement the count incremented by [incr_pop_refcount]. *)
    val decr_pop_refcount : t -> unit

    (** Atomically read whether there are any in-flight [pop] operations that may still
        read this node's [next] pointer, i.e. whether the count maintained by
        [incr_pop_refcount] and [decr_pop_refcount] is nonzero. *)
    val has_pop_refcount : t -> bool
  end

  module type S = sig @@ portable
    type node
    type t : value mod contended portable with node @@ contended portable

    (** Create a new portable intrusive stack. *)
    val create : unit -> t @ unique

    (** Push a new element onto the top of the stack. Not lock-free; spins (with a
        backoff) to wait for any ongoing [pop] to finish. *)
    val push : t -> node -> unit

    (** Remove and return the element at the head of the stack (the last element that was
        provided to [push], or return [Null] if the stack is empty). Lock-free. *)
    val pop : t -> node or_null
  end
end

module type Portable_intrusive_stack = sig @@ portable
  (** This module provides a lock-free stack in which the pointer to the next element can
      be intrusive in the node

      Example (oxcaml) usage:

      {[
        open! Core

        module Node = struct
          module T = struct
            type t =
              { field1 : string
              ; field2 : string
              ; mutable next : t or_null [@atomic]
              ; mutable pop_refcount : int [@atomic]
              }

            let create ~field1 ~field2 = { field1; field2; next = Null; pop_refcount = 0 }
            let get_next t = Atomic.Loc.get [%atomic.loc t.next]
            let set_next t x = Atomic.Loc.set [%atomic.loc t.next] x
            let incr_pop_refcount t = Atomic.Loc.incr [%atomic.loc t.pop_refcount]
            let decr_pop_refcount t = Atomic.Loc.decr [%atomic.loc t.pop_refcount]
            let has_pop_refcount t = Atomic.Loc.get [%atomic.loc t.pop_refcount] > 0
          end

          include T
          module Stack = Portable_intrusive_stack.Make (T)
        end

        let () =
          let stack = Node.Stack.create () in
          Node.Stack.push stack (Node.create ~field1:"foo" ~field2:"bar");
          Node.Stack.push stack (Node.create ~field1:"foo2" ~field2:"bar2");
          let { Node.field1; field2; _ } = Node.Stack.pop stack |> Or_null.value_exn in
          print_s [%sexp { field1 : string; field2 : string }]
        ;;
        (* prints: "((field1 foo2) (field2 bar2))" *)
      ]} *)

  include module type of struct
    include Definitions
  end

  module Make (Node : Node) : S with type node := Node.t
end
