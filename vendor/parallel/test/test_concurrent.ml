open! Core
open! Import
open! Await
open Expect_test_helpers_core

let rec fib_par parallel n =
  match n with
  | 0 | 1 -> 1
  | n ->
    let #(a, b) =
      Parallel.fork_join2
        parallel
        (fun parallel -> fib_par parallel (n - 1))
        (fun parallel -> fib_par parallel (n - 2))
    in
    a + b
;;

let%expect_test "top-level termination drains suspended tasks" =
  let cleaned_up = Atomic.make false in
  require_does_raise (fun () ->
    Parallel_scheduler.with_concurrent ~max_workers:1 (fun concurrent ->
      let source =
        match Terminator.source (Await.terminator (Concurrent.await concurrent)) with
        | This source -> source
        | Null -> failwith "Expected a terminatable scheduler"
      in
      let waiting = Await.Ivar.create () in
      let never : unit Await.Ivar.t = Await.Ivar.create () in
      let #((), ()) =
        Concurrent.spawn_join2
          concurrent
          ()
          (fun _ _ concurrent ->
            Exn.protect
              ~f:(fun () ->
                Await.Ivar.fill_exn waiting ();
                Await.Ivar.read (Concurrent.await concurrent) never [@nontail])
              ~finally:(fun () -> Atomic.set cleaned_up true) [@nontail])
          (fun _ _ concurrent ->
            Await.Ivar.read (Concurrent.await concurrent) waiting;
            Terminator.Source.terminate source)
      in
      ()));
  [%expect {| (Terminated) |}];
  print_s [%sexp (Atomic.get cleaned_up : bool)];
  [%expect {| true |}]
;;

let%expect_test "repeated wakeups with promoted and nested concurrent work" =
  let test ~max_workers =
    let messages : int Await.Ivar.t iarray =
      Iarray.init 128 ~f:(fun _ -> Await.Ivar.create ())
    in
    let replies : int Await.Ivar.t iarray =
      Iarray.init 128 ~f:(fun _ -> Await.Ivar.create ())
    in
    let a, b =
      Parallel_scheduler.with_concurrent ~max_workers (fun concurrent ->
        let #(a, b) =
          Concurrent.spawn_join2
            concurrent
            ()
            (fun _ parallel concurrent ->
              let total = ref 0 in
              for i = 0 to 127 do
                let #(reply, work) =
                  Parallel.Biased.fork_join2
                    parallel
                    (fun parallel ->
                      Parallel.heartbeat parallel ~n:1;
                      Await.Ivar.fill_exn messages.:(i) i;
                      Await.Ivar.read
                        (Concurrent.await concurrent)
                        replies.:(i) [@nontail])
                    (fun parallel -> fib_par parallel 8)
                in
                assert (reply = i);
                total := !total + work
              done;
              !total)
            (fun _ _ concurrent ->
              let total = ref 0 in
              for i = 0 to 127 do
                let message =
                  Await.Ivar.read (Concurrent.await concurrent) messages.:(i)
                in
                let reply =
                  Concurrent.spawn_join concurrent () ~f:(fun _ _ concurrent ->
                    Await.yield (Concurrent.await concurrent);
                    message)
                in
                Await.Ivar.fill_exn replies.:(i) reply;
                total := !total + reply
              done;
              !total)
        in
        a, b)
    in
    print_s [%sexp (a : int), (b : int)]
  in
  test ~max_workers:1;
  [%expect {| (4352 8128) |}];
  test ~max_workers:2;
  [%expect {| (4352 8128) |}]
;;

let%expect_test "basic concurrent-parallel" =
  let x, y = Atomic.make 0, Atomic.make 0 in
  Parallel_scheduler.with_concurrent (fun concurrent ->
    Concurrent.with_scope concurrent () ~f:(fun spawn ->
      Concurrent.spawn spawn ~f:(fun _scope parallel _concurrent ->
        Atomic.set x (fib_par parallel 10));
      Concurrent.spawn spawn ~f:(fun _scope parallel _concurrent ->
        Atomic.set y (fib_par parallel 10))));
  printf "%d %d\n" (Atomic.get x) (Atomic.get y);
  [%expect {| 89 89 |}]
;;

let%expect_test "locking in sibling tasks doesn't deadlock" =
  let (P mutex) = Capsule.Sync.Mutex.create () in
  Parallel_scheduler.with_parallel (fun parallel ->
    let #((), ()) =
      Parallel.fork_join2
        parallel
        (fun parallel ->
          Parallel.Capsule.Mutex.with_lock parallel mutex ~f:(fun parallel _ ->
            let #((), ()) =
              Parallel.fork_join2 parallel (fun _ -> printf ".") (fun _ -> printf ".")
            in
            ())
          [@nontail])
        (fun parallel ->
          Parallel.Capsule.Mutex.with_lock parallel mutex ~f:(fun parallel _ ->
            let #((), ()) =
              Parallel.fork_join2 parallel (fun _ -> printf ".") (fun _ -> printf ".")
            in
            ())
          [@nontail])
    in
    ());
  [%expect {| .... |}]
;;

let%expect_test "locking in async tasks doesn't deadlock" =
  let (P mutex) = Capsule.Sync.Mutex.create () in
  Parallel_scheduler.with_parallel ~max_workers:1 (fun parallel ->
    Parallel.Capsule.Mutex.with_lock parallel mutex ~f:(fun _ _ -> printf "."));
  Parallel_scheduler.with_parallel ~max_workers:1 (fun parallel ->
    Parallel.Capsule.Mutex.with_lock parallel mutex ~f:(fun _ _ -> printf "."));
  Parallel_scheduler.with_parallel ~max_workers:1 (fun parallel ->
    Parallel.Capsule.Mutex.with_lock parallel mutex ~f:(fun parallel _ ->
      let #((), ()) =
        Parallel.fork_join2 parallel (fun _ -> printf ".") (fun _ -> printf ".")
      in
      ())
    [@nontail]);
  [%expect {| .... |}]
;;
