open Base
open Async_kernel
open Await_kernel

(** Implementations of {!Await}, {!Sync}, and {!Yield} that use Async.

    This module is the fundamental building-block for "direct-style" Async. It allows
    executing functions or scheduling Async jobs with local capabilities to yield to the
    Async scheduler in direct style using algebraic effects.

    To use this module, you'll usually want to call one of {!run_with_sync} or
    {!run_with_yield} to obtain a {!Sync.t} or {!Yield.t}, which allow you to acquire
    synchronization primitives without blocking the Async scheduler or cooperatively yield
    to the scheduler, respectively.

    For cases where you explicitly don't want the function to start executing immediately,
    you can call {!schedule_with_sync} or {!schedule_with_yield}, which always schedule
    new Async jobs. *)

(** {1 Running functions with the capability to yield to the Async scheduler} *)

(** [run_with_sync ~f] immediately invokes [f s] with a [s : Sync.t] that uses the Async
    scheduler to synchronize. Returns a [Deferred.t] which will become determined with the
    result of [f]. *)
val run_with_sync : f:(Sync.t @ local -> 'a) @ global once -> 'a Deferred.t

(** [run_with_yield ~f] immediately invokes [f y] with a [y : Yield.t] that will yield to
    the Async scheduler on calls to [Yield.yield]. Returns a [Deferred.t] which will
    become determined with the result of [f]. *)
val run_with_yield : f:(Yield.t @ local -> 'a) @ global once -> 'a Deferred.t

(** {1 Scheduling Async jobs with the capability to yield to the Async scheduler} *)

(** [schedule_with_sync ~f] schedules [f s] to run on the Async scheduler and provides a
    [s : Sync.t] that uses the Async scheduler to synchronize. *)
val schedule_with_sync
  :  ?monitor:Monitor.t
  -> ?priority:Priority.t
  -> (Sync.t @ local -> 'a) @ global once
  -> 'a Deferred.t

(** [schedule_with_yield ~f] schedules [f y] to run on the Async scheduler and provides a
    [y : Yield.t] that will yield to the async scheduler on calls to [Yield.yield]. *)
val schedule_with_yield
  :  ?monitor:Monitor.t
  -> ?priority:Priority.t
  -> (Yield.t @ local -> 'a) @ global once
  -> 'a Deferred.t

(** {1 Interop between Await and Async} *)

(** [await_deferred w deferred] awaits until the deferred becomes determined.

    @raise [Terminated] if [w] is terminated before [deferred] becomes determined. *)
val await_deferred : Await.t @ local -> 'a Deferred.t -> 'a

(** [non_eager_await_deferred w deferred] awaits until the deferred becomes determined.
    Unlike [await_deferred], [non_eager_await_deferred] always resumes the current task in
    a new async job, even if [deferred] is already determined. This is considerably slower
    than immediately calling [Deferred.value_exn], but closer to semantics-preserving with
    regard to [Deferred.bind].

    @raise [Terminated] if [w] is terminated before [deferred] becomes determined. *)
val non_eager_await_deferred : Await.t @ local -> 'a Deferred.t -> 'a

(** [run_with_deferred w ~f] runs [f ~terminated], where [terminated] becomes determined
    when [w] is terminated. The caller is blocked until the result of [f] becomes
    determined, even if [w] is terminated. If [w] is already terminated, [f] is called
    with a [terminated] that is already determined. *)
val run_with_deferred
  :  Await.t @ local
  -> f:(terminated:unit Deferred.t -> 'a Deferred.t) @ global once
  -> 'a

(** [run_with_deferred_or_cancel] is like [run_with_deferred], except cancellation is also
    forwarded to [f]. *)
val run_with_deferred_or_cancel
  :  Await.t @ local
  -> Cancellation.t @ local
  -> f:(terminated_or_canceled:unit Deferred.t -> 'a Deferred.t) @ global once
  -> 'a

(** {1 Obtaining implementations of Await}

    Most user code should not create new implementations of {!Await.t} (instead obtaining
    one from a scheduler library), but for the rare case where you are not in a context
    with access to an {!Await.t}, you can use these two functions to obtain an {!Await.t}
    for the Async scheduler. *)

(** [run_with_await ~f] immediately invokes [f] with an [Await.t] that blocks by yielding
    to the Async scheduler. Returns a [Deferred.t] which will become determined with the
    result of [f]. *)
val run_with_await
  :  Terminator.t
  -> f:(Await.t @ local -> 'a) @ global once
  -> 'a Deferred.t

(** [schedule_with_await terminator ~f] schedules [f w] to run on the Async scheduler and
    provides a [w : Await.t] that blocks by yielding to the Async scheduler. Returns a
    [Deferred.t] which will become determined with the result of [f]. *)
val schedule_with_await
  :  ?monitor:Monitor.t
  -> ?priority:Priority.t
  -> Terminator.t
  -> f:(Await.t @ local -> 'a) @ global once
  -> 'a Deferred.t

module Expert : sig
  (** [with_sync ~f] runs [f s] as a new task with [s : Sync.t] that will resume execution
      of the task after a blocking await on the async scheduler. [with_sync] may return as
      soon as the first blocking await in [f w] is encountered. *)
  val with_sync : f:(Sync.t @ local -> unit) @ global once -> unit

  (** [with_await terminator ~f] runs [f w] as a new concurrent task with a [w : Await.t]
      that will resume execution of the task after a blocking await on the async
      scheduler. [with_await] may return as soon as the first blocking await in [f w] is
      encountered. *)
  val with_await
    :  Terminator.t @ local
    -> f:(Await.t @ local -> unit) @ global once
    -> unit

  (** [with_yield ~f] runs [f w] with a [w : Yield.t] that will yield to the async
      scheduler . *)
  val with_yield : f:(Yield.t @ local -> unit) @ global once -> unit

  (** [thread_safe_spawn execution_context f] is
      [Async_kernel_scheduler.thread_safe_enqueue_job execution_context f ()]. *)
  val thread_safe_spawn : Execution_context.t -> (unit -> unit) @ global once -> unit
end
