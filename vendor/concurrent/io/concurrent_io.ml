open! Base
open Await
open Io
module Concurrent = Concurrent_kernel
open Types

type t = Types.t =
  #{ concurrent : Io.t Concurrent.t
   ; io : Io.t
   }
[@@deriving fields ~getters]

let await t = exclave_ Concurrent.await (concurrent t)
let sync t = exclave_ Concurrent.sync (concurrent t)

module Spawn = struct
  type 'scope_ctx t = 'scope_ctx spawn =
    #{ spawn : ('scope_ctx, Io.t) Concurrent.Spawn.t
     ; io : Io.t
     }
  [@@deriving fields ~getters]

  type 'scope_ctx packed = T : 'scope_ctx t -> 'scope_ctx packed [@@unboxed]

  let concurrent #{ spawn; io } = exclave_
    #{ concurrent = Concurrent.Spawn.concurrent spawn; io }
  ;;

  let await #{ spawn; _ } = exclave_ Concurrent.Spawn.await spawn
  let scheduler #{ spawn; _ } = exclave_ Concurrent.Spawn.scheduler spawn
  let scope #{ spawn; _ } = exclave_ Concurrent.Spawn.scope spawn
  let context #{ spawn; _ } = exclave_ Concurrent.Spawn.context spawn
  let terminator #{ spawn; _ } = exclave_ Concurrent.Spawn.terminator spawn

  let with_scheduler #{ spawn; io } scheduler = exclave_
    #{ spawn = Concurrent.Spawn.with_scheduler spawn scheduler; io }
  ;;
end

[%%template
[@@@mode.default p = (portable, nonportable)]

let into_scope #{ concurrent; io } scope = exclave_
  #{ Spawn.spawn = (Concurrent.into_scope [@mode p]) concurrent scope; io }
;;]

[%%template
[@@@mode.default p = (portable, nonportable)]
[@@@mode.default u = (unique, aliased)]

let with_scope #{ concurrent; io } ctx ~f =
  (Concurrent.with_scope_and_capability [@mode p u] [@kind value_or_null & value_or_null])
    concurrent
    io
    ctx
    ~f:(fun spawn io -> f #{ Spawn.spawn; io } [@nontail])
  [@nontail]
;;

let with_scope_and_capability
  #{ concurrent; io }
  ({ capability; _ } : (_ Await.Capability.t[@kind k]) @ local p)
  ctx
  ~f
  =
  (with_scope [@mode p u]) #{ concurrent; io } ctx ~f:(fun [@inline] s ->
    (f [@inlined hint])
      s
      ({ capability; await = Spawn.await s } : (_ Await.Capability.t[@kind k])) [@nontail])
  [@nontail]
[@@kind k = (value_or_null, value_or_null & value_or_null)]
;;]

let spawn #{ Spawn.spawn; _ } ~f =
  Concurrent.spawn spawn ~f:(fun scope io concurrent ->
    f scope #{ io; concurrent } [@nontail])
;;

let spawn_with #{ Spawn.spawn; _ } ~f res =
  Concurrent.spawn_with
    spawn
    ~f:(fun scope io concurrent res -> f scope #{ io; concurrent } res [@nontail])
    res [@nontail]
;;

let spawn_daemon #{ Spawn.spawn; _ } ~f =
  Concurrent.spawn_daemon spawn ~f:(fun scope cancel io concurrent ->
    f scope cancel #{ io; concurrent } [@nontail])
;;

let spawn_daemon' #{ Spawn.spawn; _ } ~f =
  Concurrent.spawn_daemon' spawn ~f:(fun scope cancel io concurrent ->
    f scope cancel #{ io; concurrent } [@nontail])
;;

[%%template
[@@@mode.default p = (portable, nonportable)]
[@@@mode.default u = (unique, aliased)]

let spawn_join #{ concurrent; _ } ctx ~f =
  (Concurrent.spawn_join [@mode p u]) concurrent ctx ~f:(fun s io concurrent ->
    f s #{ io; concurrent })
;;

let spawn_join2 #{ concurrent; _ } ctx f1 f2 =
  (Concurrent.spawn_join2 [@mode p u])
    concurrent
    ctx
    (fun s io concurrent -> f1 s #{ io; concurrent })
    (fun s io concurrent -> f2 s #{ io; concurrent })
;;

let spawn_join3 #{ concurrent; _ } ctx f1 f2 f3 =
  (Concurrent.spawn_join3 [@mode p u])
    concurrent
    ctx
    (fun s io concurrent -> f1 s #{ io; concurrent })
    (fun s io concurrent -> f2 s #{ io; concurrent })
    (fun s io concurrent -> f3 s #{ io; concurrent })
;;

let spawn_join4 #{ concurrent; _ } ctx f1 f2 f3 f4 =
  (Concurrent.spawn_join4 [@mode p u])
    concurrent
    ctx
    (fun s io concurrent -> f1 s #{ io; concurrent })
    (fun s io concurrent -> f2 s #{ io; concurrent })
    (fun s io concurrent -> f3 s #{ io; concurrent })
    (fun s io concurrent -> f4 s #{ io; concurrent })
;;

let spawn_join5 #{ concurrent; _ } ctx f1 f2 f3 f4 f5 =
  (Concurrent.spawn_join5 [@mode p u])
    concurrent
    ctx
    (fun s io concurrent -> f1 s #{ io; concurrent })
    (fun s io concurrent -> f2 s #{ io; concurrent })
    (fun s io concurrent -> f3 s #{ io; concurrent })
    (fun s io concurrent -> f4 s #{ io; concurrent })
    (fun s io concurrent -> f5 s #{ io; concurrent })
;;

let spawn_join_n #{ concurrent; _ } ctx ~n ~f =
  (Concurrent.spawn_join_n [@mode p u]) concurrent ctx ~n ~f:(fun s io concurrent i ->
    f s #{ io; concurrent } i)
;;

let map #{ concurrent; _ } iarr ctx ~f =
  (Concurrent.map [@mode p u]) concurrent iarr ctx ~f:(fun s io concurrent a ->
    f s #{ io; concurrent } a)
;;

let race2 #{ concurrent; _ } ctx f1 f2 =
  (Concurrent.race2 [@mode p u])
    concurrent
    ctx
    (fun s cancel io concurrent -> f1 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f2 s cancel #{ io; concurrent })
;;

let race3 #{ concurrent; _ } ctx f1 f2 f3 =
  (Concurrent.race3 [@mode p u])
    concurrent
    ctx
    (fun s cancel io concurrent -> f1 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f2 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f3 s cancel #{ io; concurrent })
;;

let race4 #{ concurrent; _ } ctx f1 f2 f3 f4 =
  (Concurrent.race4 [@mode p u])
    concurrent
    ctx
    (fun s cancel io concurrent -> f1 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f2 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f3 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f4 s cancel #{ io; concurrent })
;;

let race5 #{ concurrent; _ } ctx f1 f2 f3 f4 f5 =
  (Concurrent.race5 [@mode p u])
    concurrent
    ctx
    (fun s cancel io concurrent -> f1 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f2 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f3 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f4 s cancel #{ io; concurrent })
    (fun s cancel io concurrent -> f5 s cancel #{ io; concurrent })
;;]

[%%template
[@@@mode.default p = (portable, nonportable)]

let iter #{ concurrent; _ } iarr ctx ~f =
  (Concurrent.iter [@mode p]) concurrent iarr ctx ~f:(fun s io concurrent a ->
    f s #{ io; concurrent } a)
;;]

module Scope = Concurrent.Scope

let task = Concurrent.task
let nonportable_task = Concurrent.nonportable_task

(* The kernel [Task.t] holds a function taking the task arguments in their kernel shape.
   To bridge to the concurrent_io shape, we wrap each user task function so that the inner
   closure constructs a [t] from the per-task [Io.t] and the [Concurrent.t]. *)
module Task = struct
  type 'f t = 'f Concurrent.Task.t =
    #{ fn : 'f
     ; name : string or_null
     ; affinity : int or_null
     }

  let[@inline] map_fn #{ fn; name; affinity } f = #{ fn = f fn; name; affinity }

  let spawn #{ Spawn.spawn; _ } task =
    Concurrent.Task.spawn
      spawn
      (map_fn task (fun fn ->
         fun [@inline] scope io concurrent -> fn scope #{ io; concurrent } [@nontail]))
  ;;

  let spawn_with #{ Spawn.spawn; _ } task res =
    Concurrent.Task.spawn_with
      spawn
      (map_fn task (fun fn ->
         fun [@inline] scope io concurrent res ->
         fn scope #{ io; concurrent } res [@nontail]))
      res [@nontail]
  ;;

  let spawn_daemon #{ Spawn.spawn; _ } task =
    Concurrent.Task.spawn_daemon
      spawn
      (map_fn task (fun fn ->
         fun [@inline] scope cancel io concurrent ->
         fn scope cancel #{ io; concurrent } [@nontail]))
  ;;

  let spawn_daemon' #{ Spawn.spawn; _ } task =
    Concurrent.Task.spawn_daemon'
      spawn
      (map_fn task (fun fn ->
         fun [@inline] scope cancel io concurrent ->
         fn scope cancel #{ io; concurrent } [@nontail]))
  ;;

  [%%template
  [@@@mode.default p = (portable, nonportable)]
  [@@@mode.default u = (unique, aliased)]

  let[@inline] wrap_task (task : _ t) =
    map_fn task (fun fn -> fun [@inline] s io concurrent -> fn s #{ io; concurrent })
  ;;

  let spawn_join #{ concurrent; _ } ctx task =
    (Concurrent.Task.spawn_join [@mode p u]) concurrent ctx ((wrap_task [@mode p u]) task)
  ;;

  let spawn_join2 #{ concurrent; _ } ctx t1 t2 =
    (Concurrent.Task.spawn_join2 [@mode p u])
      concurrent
      ctx
      ((wrap_task [@mode p u]) t1)
      ((wrap_task [@mode p u]) t2)
  ;;

  let spawn_join3 #{ concurrent; _ } ctx t1 t2 t3 =
    (Concurrent.Task.spawn_join3 [@mode p u])
      concurrent
      ctx
      ((wrap_task [@mode p u]) t1)
      ((wrap_task [@mode p u]) t2)
      ((wrap_task [@mode p u]) t3)
  ;;

  let spawn_join4 #{ concurrent; _ } ctx t1 t2 t3 t4 =
    (Concurrent.Task.spawn_join4 [@mode p u])
      concurrent
      ctx
      ((wrap_task [@mode p u]) t1)
      ((wrap_task [@mode p u]) t2)
      ((wrap_task [@mode p u]) t3)
      ((wrap_task [@mode p u]) t4)
  ;;

  let spawn_join5 #{ concurrent; _ } ctx t1 t2 t3 t4 t5 =
    (Concurrent.Task.spawn_join5 [@mode p u])
      concurrent
      ctx
      ((wrap_task [@mode p u]) t1)
      ((wrap_task [@mode p u]) t2)
      ((wrap_task [@mode p u]) t3)
      ((wrap_task [@mode p u]) t4)
      ((wrap_task [@mode p u]) t5)
  ;;

  let spawn_join_n #{ concurrent; _ } ctx ~n ~f =
    (Concurrent.Task.spawn_join_n [@mode p u]) concurrent ctx ~n ~f:(fun [@inline] i ->
      (wrap_task [@mode p u]) (f i))
  ;;

  let map #{ concurrent; _ } iarr ctx ~f =
    (Concurrent.Task.map [@mode p u]) concurrent iarr ctx ~f:(fun a ->
      map_fn (f a) (fun fn -> fun [@inline] s io concurrent -> fn s #{ io; concurrent }))
  ;;]

  [%%template
  [@@@mode.default u = (unique, aliased)]

  let[@inline] wrap_cancelable_task (task : _ t) =
    map_fn task (fun fn ->
      fun [@inline] s cancel io concurrent -> fn s cancel #{ io; concurrent })
  ;;

  let race2 #{ concurrent; _ } ctx t1 t2 =
    (Concurrent.Task.race2 [@mode u])
      concurrent
      ctx
      ((wrap_cancelable_task [@mode u]) t1)
      ((wrap_cancelable_task [@mode u]) t2)
  ;;

  let race3 #{ concurrent; _ } ctx t1 t2 t3 =
    (Concurrent.Task.race3 [@mode u])
      concurrent
      ctx
      ((wrap_cancelable_task [@mode u]) t1)
      ((wrap_cancelable_task [@mode u]) t2)
      ((wrap_cancelable_task [@mode u]) t3)
  ;;

  let race4 #{ concurrent; _ } ctx t1 t2 t3 t4 =
    (Concurrent.Task.race4 [@mode u])
      concurrent
      ctx
      ((wrap_cancelable_task [@mode u]) t1)
      ((wrap_cancelable_task [@mode u]) t2)
      ((wrap_cancelable_task [@mode u]) t3)
      ((wrap_cancelable_task [@mode u]) t4)
  ;;

  let race5 #{ concurrent; _ } ctx t1 t2 t3 t4 t5 =
    (Concurrent.Task.race5 [@mode u])
      concurrent
      ctx
      ((wrap_cancelable_task [@mode u]) t1)
      ((wrap_cancelable_task [@mode u]) t2)
      ((wrap_cancelable_task [@mode u]) t3)
      ((wrap_cancelable_task [@mode u]) t4)
      ((wrap_cancelable_task [@mode u]) t5)
  ;;]

  [%%template
  [@@@mode.default p = (portable, nonportable)]

  let iter #{ concurrent; _ } iarr ctx ~f =
    (Concurrent.Task.iter [@mode p]) concurrent iarr ctx ~f:(fun a ->
      map_fn (f a) (fun fn -> fun [@inline] s io concurrent -> fn s #{ io; concurrent }))
  ;;]
end

let scheduler t = exclave_ Concurrent.scheduler (concurrent t)

module Scheduler = struct
  let spawn scheduler scope task =
    Concurrent.Scheduler.spawn
      scheduler
      scope
      (Task.map_fn task (fun fn ->
         fun [@inline] scope io concurrent -> fn scope #{ io; concurrent } [@nontail]))
  ;;

  let spawn_with scheduler scope task res =
    Concurrent.Scheduler.spawn_with
      scheduler
      scope
      (Task.map_fn task (fun fn ->
         fun [@inline] scope io concurrent res ->
         fn scope #{ io; concurrent } res [@nontail]))
      res [@nontail]
  ;;

  let spawn_daemon scheduler scope task =
    Concurrent.Scheduler.spawn_daemon
      scheduler
      scope
      (Task.map_fn task (fun fn ->
         fun [@inline] scope cancel io concurrent ->
         fn scope cancel #{ io; concurrent } [@nontail]))
  ;;

  let spawn_daemon' scheduler scope task =
    Concurrent.Scheduler.spawn_daemon'
      scheduler
      scope
      (Task.map_fn task (fun fn ->
         fun [@inline] scope cancel io concurrent ->
         fn scope cancel #{ io; concurrent } [@nontail]))
  ;;
end

type capability =
  { scheduler : Io.t Concurrent.Scheduler.t
  ; io : Io.inner
  }

let to_capability t : capability Await.Capability.t = exclave_
  { await = await t
  ; capability = { scheduler = t.#concurrent.capability; io = t.#io.capability }
  }
;;

let of_capability
  ({ await; capability = { scheduler; io } } : capability Await.Capability.t)
  : t
  = exclave_
  #{ io = { await; capability = io }; concurrent = { await; capability = scheduler } }
;;
