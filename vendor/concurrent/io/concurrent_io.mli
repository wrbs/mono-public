@@ portable

open! Base
open Await
open Io
module Concurrent := Concurrent_kernel
open Types

(** [t] packages an implementation of structured concurrency together with an [Io.t]
    capability, so that operations needing to spawn concurrent tasks that perform IO can
    take a single argument providing both.

    Each spawned task is given a fresh [t] which packages the task-local [Io.t] capability
    with the implementation of concurrency, allowing the task to perform IO and to create
    further nested concurrent scopes. *)
type t = Types.t =
  #{ concurrent : Io.t Concurrent.t
   ; io : Io.t
   }

(** [io t] is the [Io.t] capability associated with [t]. *)
val io : t @ local -> Io.t @ local

(** [concurrent t] is the implementation of concurrency associated with [t]. *)
val concurrent : t @ local -> Io.t Concurrent.t @ local

(** [await t] is the implementation of awaiting associated with [t]. *)
val await : t @ local -> Await.t @ local

(** [sync t] is the implementation of synchronizing associated with [t]. *)
val sync : t @ local -> Sync.t @ local

(** The rest of this module provides a version of the {!Concurrent} interface specialized
    to work with the combined capability to perform concurrency and IO. *)

(** {1 Structured concurrency} *)

(** {2 Spawning and waiting on one or more tasks} *)

[%%template:
[@@@mode.default u = (unique, aliased)]
[@@@mode.default p = (portable, nonportable)]

(** Functions which can be executed as concurrent tasks.

    These functions are passed two arguments:

    - The {{!Concurrent.Scope.t} [Scope.t]} that the task is running in, allowing the task
      to access the scope context via {!Concurrent.Scope.context} and to spawn sibling
      tasks.
    - A fresh {!t}, packaging the task-local [Io.t] together with an implementation of
      concurrency for creating child scopes. *)
type ('scope_ctx, 'a) task_fn :=
  'scope_ctx Concurrent.Scope.t @ local
  -> (t @ local -> 'a @ contended portable u) @ local once

(** [spawn_join t b f] executes [f s u] in a concurrent task, and returns its result when
    it has finished.

    The utility of this function is primarily in spawning tasks from one concurrent
    scheduler into another - if the {!Await.t} in the implementation of concurrency
    provided to [spawn_join] yields to the current scheduler, it is possible for other
    tasks to run while the spawned task is executing. For example, this function can be
    useful to spawn tasks as concurrent threads from within [Async]. *)
val spawn_join
  :  t @ local p
  -> 'scope_ctx @ portable
  -> f:(('scope_ctx, 'a) task_fn[@mode u p]) @ once portable
  -> 'a @ contended portable u

(** [spawn_join2 t b f1 f2] executes [f1 s u] and [f2 s u] in two concurrent tasks, and
    returns when both have finished. *)
val spawn_join2
  :  t @ local p
  -> 'scope_ctx @ portable
  -> (('scope_ctx, 'a) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'b) task_fn[@mode u p]) @ once portable
  -> #('a * 'b) @ contended portable u

(** [spawn_join3 t b f1 f2 f3] executes [f1 s u], [f2 s u] and [f3 s u] in three
    concurrent tasks, and returns when all have finished. *)
val spawn_join3
  :  t @ local p
  -> 'scope_ctx @ portable
  -> (('scope_ctx, 'a) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'b) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'c) task_fn[@mode u p]) @ once portable
  -> #('a * 'b * 'c) @ contended portable u

(** [spawn_join4 t b f1 f2 f3 f4] executes [f1 s u], [f2 s u], [f3 s u] and [f4 s u] in
    four concurrent tasks, and returns when all have finished. *)
val spawn_join4
  :  t @ local p
  -> 'scope_ctx @ portable
  -> (('scope_ctx, 'a) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'b) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'c) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'd) task_fn[@mode u p]) @ once portable
  -> #('a * 'b * 'c * 'd) @ contended portable u

(** [spawn_join5 t b f1 f2 f3 f4 f5] executes [f1 s u], [f2 s u], [f3 s u], [f4 s u] and
    [f5 s u] in five concurrent tasks, and returns when all have finished. *)
val spawn_join5
  :  t @ local p
  -> 'scope_ctx @ portable
  -> (('scope_ctx, 'a) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'b) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'c) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'd) task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'e) task_fn[@mode u p]) @ once portable
  -> #('a * 'b * 'c * 'd * 'e) @ contended portable u

(** [spawn_join_n t b ~n ~f] spawns [n] concurrent tasks executing [f s u i], where [i] is
    the 0-based index of the task, waits for them all to return, and returns an iarray
    containing the results. *)
val spawn_join_n
  : ('a : value mod non_float).
  t @ local p
  -> 'scope_ctx @ portable
  -> n:int
  -> f:
       ('scope_ctx Concurrent.Scope.t @ local
        -> t @ local
        -> int
        -> 'a @ contended portable u)
     @ portable
  -> 'a Iarray.t @ contended portable u

(** [map t iarr s ~f] creates a new concurrent scope onto which a new task executing
    [f s u a] is spawned for each [a] in [iarr]. Returns an immutable array containing the
    results of each [f]. *)
val map
  : ('a : value mod non_float) ('b : value mod non_float).
  t @ local p
  -> 'a Iarray.t @ portable
  -> 'scope_ctx @ portable
  -> f:
       ('scope_ctx Concurrent.Scope.t @ contended local
        -> t @ local portable
        -> 'a @ contended portable
        -> 'b @ contended portable u)
     @ portable
  -> 'b Iarray.t @ contended portable u]

[%%template:
[@@@mode.default p = (portable, nonportable)]

(** [iter t l s ~f] creates a new concurrent scope onto which a new task executing
    [f s u a] is spawned for each [a] in [l]. *)
val iter
  :  t @ local p
  -> 'a Iarray.t @ portable
  -> 'scope_ctx @ portable
  -> f:
       ('scope_ctx Concurrent.Scope.t @ contended local
        -> t @ local portable
        -> 'a @ contended portable
        -> unit)
     @ portable
  -> unit]

(** {3 Racing tasks} *)

[%%template:
[@@@mode.default p = (portable, nonportable)]
[@@@mode.default u = (unique, aliased)]

(** Concurrent tasks which can be canceled.

    This type is like {!task_fn}, except the function is passed an additional
    {{!Await.Cancellation} cancellation token}, which it should use with awaiting
    operations so that they can be notified that they have been cancelled. *)
type ('scope_ctx, 'a) cancelable_task_fn :=
  'scope_ctx Concurrent.Scope.t @ local
  -> (Cancellation.t @ local
      -> (t @ local -> 'a Or_canceled.t @ contended portable u) @ local once)
     @ local once

(** [race2 t ctx f1 f2] executes [f1] and [f2] concurrently until one finishes, then
    cancels the other. Since both tasks can finish with a result, this returns the results
    of both tasks. *)
val race2
  :  t @ local p
  -> 'scope_ctx @ portable
  -> (('scope_ctx, 'a) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'b) cancelable_task_fn[@mode u p]) @ once portable
  -> #('a Or_canceled.t * 'b Or_canceled.t) @ contended portable u

(** [race3 t ctx f1 f2 f3] executes [f1], [f2], and [f3] concurrently until one finishes,
    then cancels the others. Since all tasks can finish with a result, this returns the
    results of all tasks. *)
val race3
  :  t @ local p
  -> 'scope_ctx @ portable
  -> (('scope_ctx, 'a) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'b) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'c) cancelable_task_fn[@mode u p]) @ once portable
  -> #('a Or_canceled.t * 'b Or_canceled.t * 'c Or_canceled.t) @ contended portable u

(** [race4 t ctx f1 f2 f3 f4] executes [f1], [f2], [f3], and [f4] concurrently until one
    finishes, then cancels the others. Since all tasks can finish with a result, this
    returns the results of all tasks. *)
val race4
  :  t @ local p
  -> 'scope_ctx @ portable
  -> (('scope_ctx, 'a) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'b) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'c) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'd) cancelable_task_fn[@mode u p]) @ once portable
  -> #('a Or_canceled.t * 'b Or_canceled.t * 'c Or_canceled.t * 'd Or_canceled.t)
     @ contended portable u

(** [race5 t ctx f1 f2 f3 f4 f5] executes [f1], [f2], [f3], [f4], and [f5] concurrently
    until one finishes, then cancels the others. Since all tasks can finish with a result,
    this returns the results of all tasks. *)
val race5
  :  t @ local p
  -> 'scope_ctx @ portable
  -> (('scope_ctx, 'a) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'b) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'c) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'd) cancelable_task_fn[@mode u p]) @ once portable
  -> (('scope_ctx, 'e) cancelable_task_fn[@mode u p]) @ once portable
  -> #('a Or_canceled.t
      * 'b Or_canceled.t
      * 'c Or_canceled.t
      * 'd Or_canceled.t
      * 'e Or_canceled.t)
     @ contended portable u]

(** {2 Structured concurrency with scopes} *)

module Scope = Concurrent.Scope

[%%template:
[@@@mode.default p = (portable, nonportable)]
[@@@mode.default u = (unique, aliased)]

(** [with_scope t ctx ~f] calls [f] with a {!Spawn.t} for spawning tasks into a new local
    scope for structured concurrency.

    The [ctx] context argument is available to spawned tasks via
    {!Concurrent.Scope.context}, allowing threading local values to concurrently spawned
    tasks.

    [with_scope] does not return until all of the (non-daemon) tasks spawned into the
    scope have finished executing. If [f] or any task in the scope raises an exception,
    then all tasks (including daemon tasks) are terminated, and [with_scope] will re-raise
    that exception only after all tasks exit. If multiple exceptions are raised to the
    scope, then [with_scope] will raise the first caught exception. *)
val with_scope
  :  t @ local p
  -> 'scope_ctx @ portable
  -> f:('scope_ctx spawn @ local p -> 'r @ u) @ local once unyielding
  -> 'r @ u

(** [with_scope_and_capability] is like [with_scope], except it also threads some
    ['cap Await.Capability.t] capability into the scope, in addition to the [Io.t] that
    [t] already provides. *)
val with_scope_and_capability
  : ('cap : k).
  t @ local p
  -> ('cap Await.Capability.t[@kind k]) @ local p
  -> 'scope_ctx @ portable
  -> f:
       ('scope_ctx spawn @ local p
        -> ('cap Await.Capability.t[@kind k]) @ local p
        -> 'r @ u)
     @ local once unyielding
  -> 'r @ u
[@@kind k = (value_or_null, value_or_null & value_or_null)]]

(** [spawn s ~f] spawns a new concurrent task to execute [f scope u] using [s] as the
    implementation of spawning.

    [scope] is the scope itself, allowing access to the context provided to {!with_scope}
    via {!Concurrent.Scope.context}, and also spawning tasks into the parent scope via
    {!Concurrent.into_scope}.

    [u] is a fresh {!t}, packaging the task-local [Io.t] together with an implementation
    of concurrency for creating further nested scopes. *)
val spawn
  :  'scope_ctx spawn @ local
  -> f:(('scope_ctx, unit) task_fn[@mode portable]) @ once portable
  -> unit

(** [spawn_with s ~f resource] spawns a new concurrent task to execute
    [f scope u resource] using [s] as the implementation of spawning.

    [resource] is a unique resource that is either guaranteed to be passed to [f] or is
    returned as part of the {!Concurrent.Failed} {!Concurrent.spawn_result} to be handled
    by the caller.

    [scope] and [u] are as in {!spawn}. *)
val spawn_with
  :  'scope_ctx spawn @ local
  -> f:
       ('scope_ctx Concurrent.Scope.t @ local
        -> t @ local portable
        -> 'resource @ contended once portable unique
        -> unit)
     @ once portable
  -> 'resource @ contended once portable unique
  -> 'resource Concurrent.spawn_result @ contended once portable unique

(** [spawn_daemon s ~f] spawns a concurrent {i daemon} task executing [f] into the given
    scope. Daemon tasks are given a cancellation token which is canceled once the outer
    scope and all non-daemon tasks spawned into it finish.

    If the scope is terminated due to an exception (from the {!with_scope} callback or
    another task), daemon tasks are {i terminated} rather than canceled. *)
val spawn_daemon
  :  'scope_ctx spawn @ local
  -> f:
       ('scope_ctx Concurrent.Scope.t @ local
        -> Cancellation.t @ local
        -> t @ local portable
        -> unit Or_canceled.t)
     @ once portable
  -> unit

(** [spawn_daemon'] is like {!spawn_daemon}, except the function given to it returns
    [unit] instead of [unit Or_canceled.t]. *)
val spawn_daemon'
  :  'scope_ctx spawn @ local
  -> f:
       ('scope_ctx Concurrent.Scope.t @ local
        -> Cancellation.t @ local
        -> t @ local portable
        -> unit)
     @ once portable
  -> unit

(** {1 Configuration for tasks} *)

(** [task f] constructs, but does not spawn, a concurrent {{!Concurrent.Task.t} task}
    which will execute [f] when spawned.

    The options [name] and [affinity] have different implementations in different
    schedulers, but generally:

    - [name] gives a human-readable name to the task for debugging purposes
    - [affinity] indicates which worker the task should execute on, modulo the total
      number of workers in the scheduler. *)
val task
  :  ?name:string
  -> ?affinity:int
  -> 'f @ once portable
  -> 'f Concurrent.Task.t @ once portable

(** [nonportable_task] is like [task], except the function it expects does not have to be
    portable. *)
val nonportable_task
  :  ?name:string
  -> ?affinity:int
  -> 'f @ once
  -> 'f Concurrent.Task.t @ once

module Task : sig
  type concurrent_io := t

  (** An ['f Task.t] is a description of a concurrent task that will execute the function
      ['f]. *)
  type 'f t = 'f Concurrent.Task.t =
    #{ fn : 'f
     ; name : string or_null
     ; affinity : int or_null
     }

  (** [spawn s task] spawns the given [task] using [s] as the implementation of spawning. *)
  val spawn
    :  'scope_ctx spawn @ local
    -> (('scope_ctx, unit) task_fn[@mode portable]) t @ once portable
    -> unit

  (** [spawn_with s task resource] spawns a new concurrent task using [s] as the
      implementation of spawning. *)
  val spawn_with
    :  'scope_ctx spawn @ local
    -> ('scope_ctx Concurrent.Scope.t @ local
        -> (concurrent_io @ local portable
            -> ('resource @ contended once portable unique -> unit) @ local once)
           @ local once)
         t
       @ once portable
    -> 'resource @ contended once portable unique
    -> 'resource Concurrent.spawn_result @ contended once portable unique

  (** [spawn_daemon s task] spawns a concurrent {i daemon} task executing [task] into the
      given scope. Daemon tasks are given a cancellation token which is canceled once the
      outer scope and all non-daemon tasks spawned into it finish.

      If the scope is terminated due to an exception, daemon tasks are {i terminated}
      rather than canceled. *)
  val spawn_daemon
    :  'scope_ctx spawn @ local
    -> ('scope_ctx Concurrent.Scope.t @ local
        -> (Cancellation.t @ local
            -> (concurrent_io @ local portable -> unit Or_canceled.t) @ local once)
           @ local once)
         t
       @ once portable
    -> unit

  (** [spawn_daemon'] is like {!spawn_daemon}, except the task function it expects returns
      [unit] instead of [unit Or_canceled.t]. *)
  val spawn_daemon'
    :  'scope_ctx spawn @ local
    -> ('scope_ctx Concurrent.Scope.t @ local
        -> (Cancellation.t @ local
            -> (concurrent_io @ local portable -> unit) @ local once)
           @ local once)
         t
       @ once portable
    -> unit

  [%%template:
  [@@@mode.default p = (portable, nonportable)]
  [@@@mode.default u = (unique, aliased)]

  (** [spawn_join t b task] executes the given [task] concurrently, and returns its result
      when it has finished. *)
  val spawn_join
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) task_fn[@mode u p]) t @ once portable
    -> 'a @ contended portable u

  (** [spawn_join2 t b task1 task2] executes [task1] and [task2] concurrently, and returns
      an unboxed tuple containing the results of the tasks when both have finished. *)
  val spawn_join2
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'b) task_fn[@mode u p]) t @ once portable
    -> #('a * 'b) @ contended portable u

  (** [spawn_join3 t b task1 task2 task3] executes [task1], [task2], and [task3]
      concurrently, and returns an unboxed tuple containing the results of the tasks when
      all three have finished. *)
  val spawn_join3
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'b) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'c) task_fn[@mode u p]) t @ once portable
    -> #('a * 'b * 'c) @ contended portable u

  (** [spawn_join4 t b task1 task2 task3 task4] executes [task1], [task2], [task3], and
      [task4] concurrently, and returns an unboxed tuple containing the results of the
      tasks when all four have finished. *)
  val spawn_join4
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'b) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'c) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'd) task_fn[@mode u p]) t @ once portable
    -> #('a * 'b * 'c * 'd) @ contended portable u

  (** [spawn_join5 t b task1 task2 task3 task4 task5] executes [task1], [task2], [task3],
      [task4], and [task5] concurrently, and returns an unboxed tuple containing the
      results of the tasks when all five have finished. *)
  val spawn_join5
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'b) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'c) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'd) task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'e) task_fn[@mode u p]) t @ once portable
    -> #('a * 'b * 'c * 'd * 'e) @ contended portable u

  (** [spawn_join_n t b ~n ~f] spawns [n] concurrent tasks executing the [Task.t]s
      returned by [f i], where [i] is the 0-based index of the task, waits for them all to
      return, and returns an iarray containing the results. *)
  val spawn_join_n
    : ('a : value mod non_float).
    concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> n:int
    -> f:(int -> (('scope_ctx, 'a) task_fn[@mode u p]) t @ once portable) @ portable
    -> 'a Iarray.t @ contended portable u

  (** [map t iarr s ~f] creates a new concurrent scope onto which a new task executing the
      [Task.t] returned by [f a] is spawned for each [a] in [iarr]. Returns an immutable
      array containing the results of each [task]. *)
  val map
    : ('a : value mod non_float) ('b : value mod non_float).
    concurrent_io @ local p
    -> 'a Iarray.t @ portable
    -> 'scope_ctx @ portable
    -> f:
         ('a @ portable
          -> ('scope_ctx Concurrent.Scope.t @ contended local
              -> (concurrent_io @ local portable -> 'b @ contended portable u)
                 @ local once)
               t
             @ once portable)
    -> 'b Iarray.t @ contended portable u]

  [%%template:
  [@@@mode.default p = (portable, nonportable)]

  (** [iter t iarr s ~f] creates a new concurrent scope onto which a new task executing
      the [Task.t] returned by [f a] is spawned for each [a] in [iarr] *)
  val iter
    :  concurrent_io @ local p
    -> 'a Iarray.t @ portable
    -> 'scope_ctx @ portable
    -> f:
         ('a @ portable
          -> ('scope_ctx Concurrent.Scope.t @ contended local
              -> (concurrent_io @ local portable -> unit) @ local once)
               t
             @ once portable)
    -> unit

  (** [race2 t ctx task1 task2] executes [task1] and [task2] concurrently until one
      finishes, then cancels the other. Since both tasks can finish with a result, this
      returns the results of both tasks *)
  val race2
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'b) cancelable_task_fn[@mode u p]) t @ once portable
    -> #('a Or_canceled.t * 'b Or_canceled.t) @ contended portable u
  [@@mode u = (aliased, unique)]

  (** [race3 t ctx task1 task2 task3] executes [task1], [task2], and [task3] concurrently
      until one finishes, then cancels the others. Since all tasks can finish with a
      result, this returns the results of all tasks *)
  val race3
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'b) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'c) cancelable_task_fn[@mode u p]) t @ once portable
    -> #('a Or_canceled.t * 'b Or_canceled.t * 'c Or_canceled.t) @ contended portable u
  [@@mode u = (aliased, unique)]

  (** [race4 t ctx task1 task2 task3 task4] executes [task1], [task2], [task3], and
      [task4] concurrently until one finishes, then cancels the others. Since all tasks
      can finish with a result, this returns the results of all tasks *)
  val race4
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'b) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'c) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'd) cancelable_task_fn[@mode u p]) t @ once portable
    -> #('a Or_canceled.t * 'b Or_canceled.t * 'c Or_canceled.t * 'd Or_canceled.t)
       @ contended portable u
  [@@mode u = (aliased, unique)]

  (** [race5 t ctx task1 task2 task3 task4 task5] executes [task1], [task2], [task3],
      [task4], and [task5] concurrently until one finishes, then cancels the others. Since
      all tasks can finish with a result, this returns the results of all tasks *)
  val race5
    :  concurrent_io @ local p
    -> 'scope_ctx @ portable
    -> (('scope_ctx, 'a) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'b) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'c) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'd) cancelable_task_fn[@mode u p]) t @ once portable
    -> (('scope_ctx, 'e) cancelable_task_fn[@mode u p]) t @ once portable
    -> #('a Or_canceled.t
        * 'b Or_canceled.t
        * 'c Or_canceled.t
        * 'd Or_canceled.t
        * 'e Or_canceled.t)
       @ contended portable u
  [@@mode u = (aliased, unique)]]
end

(** {1 Lower-level internals} *)

(** {2 Direct handles to the concurrent scheduler} *)

(** [scheduler t] is the scheduler associated with [t]. *)
val scheduler : t @ local -> Io.t Concurrent.Scheduler.t @ local

module Scheduler : sig
  type concurrent_io := t

  (** [Scheduler.t] is the type representing a handle to a concurrent scheduler that
      threads an [Io.t] capability through each spawned task. A handle to the scheduler
      allows spawning unstructured concurrent tasks. *)
  type t := Io.t Concurrent.Scheduler.t

  (** [spawn scheduler scope task] spawns a new concurrent task into the given [scope] to
      execute the given [task] using the scheduler [scheduler]. *)
  val spawn
    :  t @ local
    -> 'scope_ctx Concurrent.Scope.t @ local
    -> (('scope_ctx, unit) task_fn[@mode portable]) Concurrent.Task.t @ once portable
    -> unit

  (** [spawn_with scheduler scope task resource] spawns a new concurrent task to execute
      the given [task], using the scheduler [scheduler] providing it with some unique
      [resource].

      The [resource] is guaranteed to either be passed to [f], or returned as part of the
      {!Concurrent.Failed} {!Concurrent.spawn_result} to be handled by the caller. *)
  val spawn_with
    :  t @ local
    -> 'scope_ctx Concurrent.Scope.t @ local
    -> ('scope_ctx Concurrent.Scope.t @ local
        -> (concurrent_io @ local portable
            -> ('resource @ contended once portable unique -> unit) @ local once)
           @ local once)
         Concurrent.Task.t
       @ once portable
    -> 'resource @ contended once portable unique
    -> 'resource Concurrent.spawn_result @ contended once portable unique

  (** [spawn_daemon scheduler scope task] spawns a concurrent {i daemon} task executing
      [task] into the given scope. Daemon tasks are given a cancellation token which is
      canceled once the outer scope and all non-daemon tasks spawned into it finish.

      If the scope is terminated due to an exception, daemon tasks are {i terminated}
      rather than canceled. *)
  val spawn_daemon
    :  t @ local
    -> 'scope_ctx Concurrent.Scope.t @ local
    -> (('scope_ctx, unit) cancelable_task_fn[@mode portable]) Concurrent.Task.t
       @ once portable
    -> unit

  (** [spawn_daemon'] is like {!spawn_daemon}, except the task function it expects returns
      [unit] instead of [unit Or_canceled.t]. *)
  val spawn_daemon'
    :  t @ local
    -> 'scope_ctx Concurrent.Scope.t @ local
    -> ('scope_ctx Concurrent.Scope.t @ local
        -> (Cancellation.t @ local
            -> (concurrent_io @ local portable -> unit) @ local once)
           @ local once)
         Concurrent.Task.t
       @ once portable
    -> unit
end

(** {2 The [Spawn] capability} *)

module Spawn : sig
  type concurrent_io := t

  (** [t] is the type representing the ability to spawn concurrent tasks (with an [Io.t]
      capability threaded through) into a particular {!Scope.t}. Operations that need to
      spawn tasks into a containing scope take a [t] that provides an implementation of
      spawning for them to use, and call {!spawn} to spawn tasks onto the scope.

      ['scope_ctx] is the type of the context associated with the containing
      {{!Concurrent.Scope.t} [Scope.t]}, and is passed to all spawned tasks
      [@ contended local]. *)
  type 'scope_ctx t = 'scope_ctx spawn =
    #{ spawn : ('scope_ctx, Io.t) Concurrent.Spawn.t
     ; io : Io.t
     }

  type 'scope_ctx packed = T : 'scope_ctx t -> 'scope_ctx packed [@@unboxed]

  (** [spawn t] is the underlying {!Concurrent.Spawn.t}. *)
  val spawn : 'scope_ctx t @ local -> ('scope_ctx, Io.t) Concurrent.Spawn.t @ local

  (** [io t] is the [Io.t] capability associated with [t]. *)
  val io : 'scope_ctx t @ local -> Io.t @ local

  (** [concurrent t] is a {!concurrent_io} packaging [t]'s implementation of concurrency
      and [Io.t] capability. *)
  val concurrent : 'scope_ctx t @ local -> concurrent_io @ local

  (** [await t] is [Concurrent.Spawn.await (spawn t)]. *)
  val await : _ t @ local -> Await.t @ local

  (** [scheduler t] is [Concurrent.Spawn.scheduler (spawn t)]. *)
  val scheduler : _ t @ local -> Io.t Concurrent.Scheduler.t @ local

  (** [scope t] is the {!Concurrent.Scope} associated with [t]. *)
  val scope : 'scope_ctx t @ local -> 'scope_ctx Concurrent.Scope.t @ local

  (** [context t] is [Concurrent.Scope.context (scope t)]. *)
  val context : 'scope_ctx t @ local -> 'scope_ctx @ contended local portable

  (** [terminator t] is [Concurrent.Scope.terminator (scope t)]. *)
  val terminator : _ t @ local -> Terminator.t @ local

  (** [with_scheduler t scheduler] is a capability providing the ability to spawn tasks
      guarded by the scope associated with [t], but running on the concurrent scheduler
      [scheduler]. *)
  val with_scheduler
    :  'scope_ctx t @ local
    -> Io.t Concurrent.Scheduler.t @ local
    -> 'scope_ctx t @ local
end

(** {2 Constructing {!t}s} *)

[%%template:
[@@@mode.default p = (portable, nonportable)]

(** [into_scope t scope] is a {!Spawn.t} which spawns tasks into the given scope, using
    [t] as the implementation of concurrency. *)
val into_scope
  :  t @ local p
  -> 'scope_ctx Concurrent.Scope.t @ local
  -> 'scope_ctx Spawn.t @ local p]

(** {2 Representing a {!t} as an {!Await.Capability.t}} *)

(** A [Concurrent.Io.t] can also be represented as an {!Await.Capability.t} *)

type capability =
  { scheduler : Io.t Concurrent.Scheduler.t
  ; io : Io.inner
  }

val to_capability : t @ local -> capability Await.Capability.t @ local
val of_capability : capability Await.Capability.t @ local -> t @ local
