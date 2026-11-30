open! Core

(** Adds an event to the queue, dropping the oldest queued event if the queue is already
    at capacity. *)
val enqueue : 'a Queue.t -> 'a -> unit
