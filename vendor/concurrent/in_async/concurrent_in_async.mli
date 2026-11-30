open! Core
open Async_kernel
open Await_kernel
module Concurrent := Concurrent_kernel

(** An implementation of concurrency that uses {!Async} to spawn concurrent tasks.

    To use this module, usually you'll want to call {!run_with_concurrent}, which
    immediately invokes a function with a {!Concurrent.t} that spawns tasks onto the async
    scheduler. For cases where you explicitly don't want the function to start executing
    immediately, you can call {!schedule_with_concurrent}, which always schedules a new
    Async job.

    {1 Example}

    {[
      open Async

      let result = Ivar.create ();;

      Concurrent_in_async.run_with_concurrent Await.Terminator.unkillable ~f:(fun conc ->
        (* Create a new scope for concurrent tasks to be spawned in *)
        Concurrent.with_scope conc () ~f:(fun s ->
          (* [Concurrent.spawn_onto_initial] allows nonportable tasks to be spawned *)
          Concurrent.spawn_onto_initial s ~f:(fun _ _ _c ->
            Ivar.fill_exn result "hello from another concurrent task"))
        [@nontail])
    ]}

    The {{!Concurrent.with_options} spawn options} are interpreted as follows:

    - [affinity]: Ignored
    - [name]: Ignored *)

(** [run_with_concurrent terminator ~f] immediately invokes [f conc], where [conc] is an
    implementation of concurrency which spawns tasks onto the async scheduler. Returns a
    [Deferred.t] which will become determined with the result of [f] when it returns.

    The tasks are given {{!Capsule.Access.t} access} to the {{!Capsule.Initial.k} initial}
    capsule, which allows them to run nonportable functions via
    {!Concurrent.spawn_onto_initial}.

    [?monitor] and [?priority], if passed, are forwarded onto {!Async.schedule} when
    spawning tasks; [f] itself runs in the current async job. *)
val run_with_concurrent
  :  ?monitor:Monitor.t
  -> ?priority:Priority.t
  -> Terminator.t @ local
  -> f:(Capsule.Initial.k Capsule.Access.boxed Concurrent.t @ local -> 'a) @ once
  -> 'a Deferred.t

(** [schedule_with_concurrent terminator ~f] is like {!run_with_concurrent}, except that
    [f conc] is scheduled as a new async job rather than being invoked immediately.

    [?monitor] and [?priority], if passed, are forwarded onto {!Async.schedule}, both for
    the job running [f] and when spawning tasks. *)
val schedule_with_concurrent
  :  ?monitor:Monitor.t
  -> ?priority:Priority.t
  -> Terminator.t @ local
  -> f:(Capsule.Initial.k Capsule.Access.boxed Concurrent.t @ local -> 'a) @ once
  -> 'a Deferred.t

(** [scheduler ?monitor ?priority ()] is a handle that allows spawning concurrent tasks in
    the Async scheduler. *)
val scheduler
  :  ?monitor:Monitor.t
  -> ?priority:Priority.t
  -> unit
  -> Capsule.Initial.k Capsule.Access.boxed Concurrent.Scheduler.t

(** [spawn_deferred spawn ~f] spawns a deferred-returning task executing
    [f scope access concurrent] using [spawn] *)
val spawn_deferred
  :  ('scope_ctx, Capsule.Initial.k Capsule.Access.boxed) Concurrent.Spawn.t @ local
  -> f:
       ('scope_ctx Concurrent.Scope.t @ local
        -> Capsule.Initial.k Capsule.Access.boxed @ local
        -> Capsule.Initial.k Capsule.Access.boxed Concurrent.t @ local
        -> unit Deferred.t)
     @ once
  -> unit

(** [spawn_join ?monitor sched ~f] schedules [f c] to run on the scheduler [sched] and
    returns a [Deferred.t] that will become determined with its result.

    If [f] raises, the exception is reported to the async monitor [monitor], which
    defaults to the current monitor. *)
val spawn_join
  : ('a : value mod contended).
  ?monitor:Monitor.t
  -> 'ctx Concurrent.Scheduler.t @ local
  -> f:('ctx @ local -> 'ctx Concurrent.t @ local portable -> 'a @ portable)
     @ once portable
  -> 'a Deferred.t

(** Capabilities for submitting jobs to the async scheduler from other threads *)
module Portable : sig
  (** [scheduler ()] is a handle that allows spawning concurrent tasks in the Async
      scheduler from other threads. It uses the thread-safe external job queue in the
      async scheduler under the hood, so is less efficient than the non-portable
      [scheduler] if you don't need to spawn tasks from arbitrary threads. Spawned tasks
      inherit the Async execution context that was active when [scheduler] was called.

      {b Usage example}

      {[
        open! Core
        open! Async
        open! Await

        let print_endline = Capsule.Initial.Data.wrap Async_unix.Print.print_endline

        let () =
          let scheduler = Concurrent_in_async.Portable.scheduler () in
          Mdx_async.run (fun () ->
            Concurrent_in_async.schedule_with_concurrent
              Terminator.unkillable
              ~f:(fun conc ->
                Concurrent.with_scope conc () ~f:(fun s ->
                  (* Spawn a thread, given the handle to the scheduler *)
                  Concurrent.spawn
                    (Concurrent_in_thread.spawn_into s)
                    ~f:(fun scope _ conc ->
                      (* Construct a Concurrent.Spawn.t that spawns using the async
                         scheduler into the current scope *)
                      let spawn =
                        Concurrent.Spawn.with_scheduler
                          (Concurrent.Spawn.create conc ~scope)
                          scheduler
                      in
                      (* We can now spawn tasks into the async scheduler *)
                      Concurrent.spawn spawn ~f:(fun _ access _ ->
                        (* Those tasks get access to the initial capsule, which they can
                           use to call functions that use async *)
                        let print_endline =
                          Capsule.Data.unwrap
                            ~access:(Capsule.Access.unbox access)
                            print_endline
                        in
                        print_endline "Hello from async!")
                      [@nontail])
                  [@nontail])))
        ;;
      ]} *)
  val scheduler
    :  unit
    -> Capsule.Initial.k Capsule.Access.boxed Concurrent.Scheduler.t @ portable

  (** [scheduler_with_context execution_context] is a handle that allows spawning
      concurrent tasks in the Async scheduler with a given execution context. It can be
      called from outside Async. *)
  val scheduler_with_context
    :  Execution_context.t Capsule.Initial.Data.t
    -> Capsule.Initial.k Capsule.Access.boxed Concurrent.Scheduler.t @ portable
    @@ portable
end
