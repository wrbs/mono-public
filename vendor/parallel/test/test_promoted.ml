open! Core
open! Await
module Mutex = Capsule.Sync.Mutex
open! Import
open Expect_test_helpers_core

(* Leaves promoted jobs in the queue until their results are requested. This scheduler is
   used to exercise promoted-but-not-stolen promise states. *)
module Lazy_scheduler = struct
  module Jobs = Unique.Lockfree_stack
  module Scheduler = Parallel.For_scheduler

  type t =
    { tasks : (unit -> unit) aliased Jobs.t
    ; subtasks : (unit -> unit) aliased Jobs.t
    }

  let create () = { tasks = Jobs.create (); subtasks = Jobs.create () }
  let enqueue jobs f = Jobs.push jobs { aliased = f }

  let run (jobs : (unit -> unit) aliased Jobs.t) =
    match Jobs.pop_or_null jobs with
    | Null -> failwith "No scheduled job"
    | This { aliased = f } -> Scheduler.without_heartbeat (fun () -> f ())
  ;;

  let start (type a : value mod contended portable) t (f : _ @ local -> a) =
    let result = Await.Ivar.create () in
    let root =
      Scheduler.root_exn
        (fun parallel ->
          Await.Ivar.fill_exn
            result
            (Scheduler.Result.globalize
               (Scheduler.Result.try_with (fun () -> f parallel))))
        ~task:(fun f -> enqueue t.tasks f)
        ~subtask:(fun f -> enqueue t.subtasks f)
        ~try_wake:(fun ~n:_ -> ())
    in
    Scheduler.without_heartbeat (fun () -> root ());
    result
  ;;

  let result_exn
    (type a : value mod contended portable)
    (result : a Scheduler.Result.t Await.Ivar.t)
    =
    match Await.Ivar.peek result with
    | Null -> failwith "Root has not completed"
    | This result -> Scheduler.Result.ok_exn result
  ;;

  let expect_empty t =
    Expect_test_helpers_core.require (Jobs.is_empty t.tasks);
    Expect_test_helpers_core.require (Jobs.is_empty t.subtasks)
  ;;
end

let%expect_test "promoted job claimed by its parent runs exactly once" =
  let scheduler = Lazy_scheduler.create () in
  let calls = Atomic.make 0 in
  let result =
    Lazy_scheduler.start scheduler (fun parallel ->
      let #(a, b) =
        Parallel.fork_join2
          parallel
          (fun parallel ->
            Parallel.heartbeat parallel ~n:1;
            20)
          (fun _ ->
            Atomic.incr calls;
            22)
      in
      a + b)
  in
  print_s [%sexp (Lazy_scheduler.result_exn result : int), (Atomic.get calls : int)];
  [%expect {| (42 1) |}];
  Lazy_scheduler.run scheduler.subtasks;
  print_s [%sexp (Atomic.get calls : int)];
  [%expect {| 1 |}];
  Lazy_scheduler.expect_empty scheduler
;;

let%expect_test "promoted job finishes before its parent joins" =
  let scheduler = Lazy_scheduler.create () in
  let trigger = Trigger.create () in
  let calls = Atomic.make 0 in
  let result =
    Lazy_scheduler.start scheduler (fun parallel ->
      let await = Parallel.For_scheduler.await parallel Terminator.unkillable in
      let #(a, b) =
        Parallel.Biased.fork_join2
          parallel
          (fun parallel ->
            Parallel.heartbeat parallel ~n:1;
            Await.await_never_terminated await trigger;
            20)
          (fun _ ->
            Atomic.incr calls;
            22)
      in
      a + b)
  in
  Expect_test_helpers_core.require (Await.Ivar.is_empty result);
  Lazy_scheduler.run scheduler.subtasks;
  Expect_test_helpers_core.require (Await.Ivar.is_empty result);
  Trigger.Source.signal (Trigger.source trigger);
  Lazy_scheduler.run scheduler.tasks;
  print_s [%sexp (Lazy_scheduler.result_exn result : int), (Atomic.get calls : int)];
  [%expect {| (42 1) |}];
  Lazy_scheduler.expect_empty scheduler
;;

let%expect_test "signal between checking a trigger and installing its continuation" =
  let scheduler = Lazy_scheduler.create () in
  let result =
    Lazy_scheduler.start scheduler (fun parallel ->
      let await = Parallel.For_scheduler.await parallel Terminator.unkillable in
      Sync.with_
        ~yield:Null
        ~sync:(fun #(sync, { global = trigger }) ->
          Trigger.Source.signal (Trigger.source trigger);
          Sync.Expert.sync_without_checking_trigger sync ~on:trigger [@nontail])
        (Await.sync await)
        ~f:(fun sync ->
          let await = (Await.Expert.with_sync [@alloc stack]) await sync in
          for _ = 1 to 1_000 do
            Await.await_never_terminated await (Trigger.create ())
          done;
          1_000) [@nontail])
  in
  print_s [%sexp (Lazy_scheduler.result_exn result : int)];
  [%expect {| 1000 |}];
  Lazy_scheduler.expect_empty scheduler
;;

let%expect_test "yielded roots return to the task queue" =
  let scheduler = Lazy_scheduler.create () in
  let result =
    Lazy_scheduler.start scheduler (fun parallel ->
      let await = Parallel.For_scheduler.await parallel Terminator.unkillable in
      Await.yield await;
      42)
  in
  Expect_test_helpers_core.require (Await.Ivar.is_empty result);
  Expect_test_helpers_core.require (Lazy_scheduler.Jobs.is_empty scheduler.subtasks);
  Lazy_scheduler.run scheduler.tasks;
  print_s [%sexp (Lazy_scheduler.result_exn result : int)];
  [%expect {| 42 |}];
  Lazy_scheduler.expect_empty scheduler
;;

let%expect_test "failed parent waits for a claimed sibling before reraising" =
  let scheduler = Lazy_scheduler.create () in
  let resume_parent = Trigger.create () in
  let start_child = Trigger.create () in
  let child_claimed = Trigger.create () in
  let child_finished = Atomic.make false in
  let (P mutex) = Mutex.create () in
  let result =
    Lazy_scheduler.start scheduler (fun parallel ->
      let await = Parallel.For_scheduler.await parallel Terminator.unkillable in
      let #(a, b) =
        Parallel.Biased.fork_join2
          parallel
          (fun parallel ->
            Parallel.heartbeat parallel ~n:1;
            Await.await_never_terminated await resume_parent;
            failwith "left")
          (fun parallel ->
            Trigger.Source.signal (Trigger.source child_claimed);
            Parallel.Capsule.Mutex.with_lock parallel mutex ~f:(fun _ _ ->
              Atomic.set child_finished true;
              (failwith "right" : int)))
      in
      a + b)
  in
  Concurrent_in_thread.with_blocking Terminator.unkillable ~f:(fun concurrent ->
    Concurrent.with_scope concurrent () ~f:(fun spawn ->
      Concurrent.spawn spawn ~f:(fun _ _ concurrent ->
        Await.await_never_terminated (Concurrent.await concurrent) start_child;
        Lazy_scheduler.run scheduler.subtasks);
      (* Hold the child in a bounded critical section while resuming the parent. The child
         has already claimed its promise when it signals [child_claimed]. *)
      Mutex.with_lock Sync.blocking mutex ~f:(fun _ _ ->
        Trigger.Source.signal (Trigger.source start_child);
        Sync.Expert.sync Sync.blocking ~on:child_claimed;
        Trigger.Source.signal (Trigger.source resume_parent);
        Lazy_scheduler.run scheduler.tasks;
        Expect_test_helpers_core.require (Await.Ivar.is_empty result);
        Expect_test_helpers_core.require (not (Atomic.get child_finished)))));
  require (Atomic.get child_finished);
  require (Await.Ivar.is_empty result);
  Lazy_scheduler.run scheduler.subtasks;
  require_does_raise (fun () -> ignore (Lazy_scheduler.result_exn result : int));
  [%expect {| (Failure left) |}];
  Lazy_scheduler.expect_empty scheduler
;;
