open! Base
open Await_kernel
open Capsule_blocking_sync [@@alert "-deprecated"]
module Futex = Await_blocking_futex
module TLS = Basement.Stdlib_shim.Domain.Safe.TLS

let awaiting_key =
  TLS.new_key (fun () ->
    let futex = Futex.create () in
    Trigger.Awaiting.create ~f:Futex.signal futex)
;;

let sync #({ portended = () }, { global = trigger }) =
  if not (Trigger.is_signalled trigger)
  then (
    (* We use TLS as a cache and ideally it should give a separate futex for each thread
       to reduce spurious wakeups. However, we do not actually depend on the futex or the
       awaiting state value being separate for each thread for correctness. *)
    let awaiting = TLS.get awaiting_key in
    match Trigger.set_awaiting trigger awaiting with
    | Set futex ->
      let[@inline] rec loop count =
        if not (Trigger.is_signalled trigger)
        then
          (* We might spuriously wakeup even if [Futex.signal] has not been called, so we
             need to loop around again to check. *)
          loop (Futex.wait futex ~count)
      in
      loop (Futex.count futex)
    | Already_signalled -> ())
;;

let yield _ = yield ()
let sync = Sync.create ~sync ~yield:(This yield) ()
