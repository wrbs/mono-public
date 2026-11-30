open Base
include Await_kernel_intf

type inner =
  { sync : Sync.t
  ; terminator : Terminator.t
  }

type t = inner aliased

let%template create ~sync ~terminator =
  { aliased = { sync; terminator } } [@exclave_if_stack a]
[@@alloc a @ l = (stack_local, heap_global)]
;;

let terminator { aliased = { terminator; _ } } = exclave_ terminator
let sync { aliased = { sync; _ } } = exclave_ sync

let call_sync t trigger =
  Sync.Expert.sync_without_checking_trigger (sync t) ~on:trigger [@nontail]
;;

let await t ~on_terminate ~on:trigger =
  if not (Trigger.is_signalled trigger)
  then (
    (match Terminator.add_trigger (terminator t) on_terminate with
     | Terminated -> Trigger.Source.signal on_terminate
     | Attached | Signaled -> ());
    call_sync t trigger [@nontail])
;;

let await_until_terminated t trigger =
  match Terminator.add_trigger (terminator t) (Trigger.source trigger) with
  | Attached -> call_sync t trigger
  | Terminated -> Trigger.Source.signal (Trigger.source trigger)
  | Signaled -> ()
;;

let await_until_terminated_or_canceled w cancellation trigger =
  match Cancellation.add_trigger cancellation (Trigger.source trigger) with
  | Attached -> await_until_terminated w trigger
  | Canceled -> Trigger.Source.signal (Trigger.source trigger)
  | Signaled -> ()
;;

let await_never_terminated t trigger =
  if not (Trigger.is_signalled trigger) then call_sync t trigger
;;

let await_with_terminate t trigger ~terminate r : Trigger.Dropped_or_already_signalled.t =
  if Trigger.is_signalled trigger
  then Dropped
  else (
    (* The logic below is optimized for size with the assumption that termination is a
       rare event. This means that [signal] is rarely called and the [drop] at the end is
       needed. *)
    let on_terminate = Trigger.create_with_action ~f:terminate r in
    (match Terminator.add_trigger (terminator t) (Trigger.source on_terminate) with
     | Terminated -> Trigger.Source.signal (Trigger.source on_terminate)
     | Attached | Signaled -> ());
    call_sync t trigger;
    Trigger.drop on_terminate)
;;

let await_with_terminate_or_cancel t cancellation trigger ~terminate_or_cancel request
  : Trigger.Dropped_or_already_signalled.t
  =
  if Trigger.is_signalled trigger
  then Dropped
  else (
    (* The logic below is optimized for size with the assumption that termination and
       cancellation are rare events. This means that [signal] is rarely called and the
       [drop] at the end is needed. *)
    let on_terminate_or_cancel =
      Trigger.create_with_action ~f:terminate_or_cancel request
    in
    if match
         Cancellation.add_trigger cancellation (Trigger.source on_terminate_or_cancel)
       with
       | Canceled -> true
       | Attached | Signaled ->
         (match
            Terminator.add_trigger (terminator t) (Trigger.source on_terminate_or_cancel)
          with
          | Terminated -> true
          | Attached | Signaled -> false)
    then Trigger.Source.signal (Trigger.source on_terminate_or_cancel);
    call_sync t trigger;
    Trigger.drop on_terminate_or_cancel)
;;

let is_terminated t = Terminator.is_terminated (terminator t) [@nontail]
let with_terminator t terminator = exclave_ { aliased = { t.aliased with terminator } }
let check_terminated t = Terminator.check (terminator t) [@nontail]

let yield t =
  check_terminated t;
  Sync.yield (sync t) [@nontail]
;;

let is_canceled t c = Cancellation.is_canceled c ~terminator:(terminator t) [@nontail]
let check_canceled t c = Cancellation.check c ~terminator:(terminator t) [@nontail]

module For_testing = struct
  let never = create ~sync:Sync.For_testing.never ~terminator:Terminator.unkillable
end

module Expert = struct
  let%template create = (create [@alloc a]) [@@alloc a @ l = (stack_local, heap_global)]

  let%template with_sync { aliased = { terminator; _ } } sync =
    (create [@alloc a]) ~terminator ~sync [@exclave_if_stack a]
  [@@alloc a @ l = (stack_local, heap_global)]
  ;;
end
