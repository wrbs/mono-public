open! Core

let max_queued_events = 100_000

let enqueue (type a) (queue : a Queue.t) (event : a) =
  if Queue.length queue >= max_queued_events then ignore (Queue.dequeue_exn queue : a);
  Queue.enqueue queue event
;;
