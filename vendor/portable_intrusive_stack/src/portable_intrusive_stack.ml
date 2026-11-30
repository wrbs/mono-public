open! Base
open! Portable
include Portable_intrusive_stack_intf.Definitions

module [@inline] Make (Node : Node) = struct
  type node = Node.t
  type t = node or_null Atomic.t

  (* This is a Treiber stack, with a per-node count of in-flight [pop]s ([pop_refcount]),
     used like a hazard pointer to avoid the ABA problem.

     [pop] increments the head node's refcount and then re-validates that the node is
     still the head before reading [next], holding the refcount until its
     [compare_and_set] resolves. [push] refuses to (re)install a node until that node's
     refcount drops to zero. *)

  let create () = Atomic.make Null

  let rec wait_until_no_pop_refcount node backoff =
    if Node.has_pop_refcount node
    then wait_until_no_pop_refcount node (Backoff.once backoff)
  ;;

  let rec do_push t node backoff =
    (* Wait for any in-flight [pop]s that may still read this node's [next] (see the
       comment at the top of [Make]); pushing before they finish would reintroduce the ABA
       problem. *)
    wait_until_no_pop_refcount
      node
      (Backoff.create
       (* We use a separate backoff for waiting as it is a different source of contention
          and bound the upper wait log low because we are using this backoff, above, to
          wait for another thread which might be holding onto a pop refcount for a node *)
         ~upper_wait_log:8
         ());
    let head = Atomic.get t in
    (* 1. Set the queue as the tail of the node. If the CAS below fails, this will be
          overwritten by the next loop, so does not need to be synchronized *)
    (Node.set_next [@inlined hint]) node head;
    match
      (* 2. Try to set the node as the new head of the queue *)
      Atomic.compare_and_set t ~if_phys_equal_to:head ~replace_with:(This node)
    with
    | Set_here -> ()
    | Compare_failed -> do_push t node (Backoff.once backoff)
  ;;

  let push t node = do_push t node Backoff.default

  let rec do_pop t backoff =
    match Atomic.get t with
    | Null -> Null
    | This head as prev ->
      (* Protect [head] from being re-pushed (and hence its [next] from going stale) while
         we hold the refcount. *)
      Node.incr_pop_refcount head;
      (* The increment only protects us if [head] is still the head afterwards: a pusher
         may have passed its refcount check before our increment landed. Re-validate, and
         start over if we lost that race. If re-validation succeeds, [head] cannot be
         re-pushed until we decrement, so the [next] we read below stays accurate for as
         long as [t] still points at [head]. *)
      if not (phys_equal (Atomic.get t) prev)
      then (
        Node.decr_pop_refcount head;
        do_pop t (Backoff.once backoff))
      else (
        let next = (Node.get_next [@inlined hint]) head in
        match
          (* Try to swap the queue with the tail. *)
          Atomic.compare_and_set t ~if_phys_equal_to:prev ~replace_with:next
        with
        | Set_here ->
          (Node.set_next [@inlined hint]) head Null;
          Node.decr_pop_refcount head;
          This head
        | Compare_failed ->
          Node.decr_pop_refcount head;
          do_pop t (Backoff.once backoff))
  ;;

  let pop t = do_pop t Backoff.default
end
