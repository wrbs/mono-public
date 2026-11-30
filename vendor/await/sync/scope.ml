open! Base
open! Import

module Live : sig @@ portable
  type count : immediate

  (** Live count starts at [1] to include the thread of control that created the count. *)
  val one : count

  type t = count Atomic.Loc.t

  (** [incr t] increments the live count [t] unless it is zero.

      @raise Invalid_argument in case the count is zero. *)
  val incr : t @ contended local -> unit

  (** [decr t] decrements the live count [t] and returns [true] if the result was zero and
      [false] otherwise.

      It is a fatal error to decrement the count after it has reached zero. *)
  val decr : t @ contended local -> bool
end = struct
  type count = int

  let one = 1

  type t = int Atomic.Loc.t

  let[@inline] incr count =
    (* We allow non-local counts and need to ensure that we don't increment after 0. *)
    let[@inline] rec loop count backoff =
      let n = Atomic.Loc.get count in
      if n = 0
      then invalid_arg "Scope: already finished"
      else (
        match
          Atomic.Loc.compare_and_set count ~if_phys_equal_to:n ~replace_with:(n + 1)
        with
        | Set_here -> ()
        | Compare_failed -> loop count (Backoff.once backoff))
    in
    loop count Backoff.default
  ;;

  let[@inline] decr count =
    let prior = Atomic.Loc.fetch_and_add count (-1) in
    assert%debug (1 <= prior);
    prior = 1
  ;;
end

type ('a : value_or_null) inner =
  { mutable tasks_count : Live.count [@atomic]
  ; mutable daemons_count : Live.count [@atomic]
  ; finished : Trigger.Source.t
  ; daemon_cancellation : Cancellation.t
  ; mutable failure : (exn * Backtrace.t) or_null [@atomic]
  ; context : 'a @@ contended portable
  ; terminator : Terminator.t
  }

type ('a : value_or_null) t = { inner : 'a inner @@ contended global portable }
[@@unboxed]

let terminator { inner = { terminator; _ } } = terminator

let terminate t =
  Terminator.Source.terminate
    (Terminator.source (terminator t)
     (* Scopes always have a terminatable terminator *)
     |> Or_null.value_exn)
;;

let context { inner = { context; _ } } = context

let raised { inner = { terminator; _ } as inner } exn bt =
  match (Atomic.Loc.get [%atomic.loc inner.failure] : (exn * Backtrace.t) or_null) with
  | Null ->
    (match
       Atomic.Loc.compare_and_set
         [%atomic.loc inner.failure]
         ~if_phys_equal_to:Null
         ~replace_with:(This (exn, bt))
     with
     | Compare_failed -> ()
     | Set_here ->
       Or_null.iter ~f:Terminator.Source.terminate (Terminator.source terminator))
  | This _ -> ()
;;

let decr_daemons t =
  if Live.decr [%atomic.loc t.inner.daemons_count]
  then Trigger.Source.signal t.inner.finished [@nontail]
;;

let decr_tasks t =
  if Live.decr [%atomic.loc t.inner.tasks_count]
  then (
    Or_null.iter
      (Cancellation.source t.inner.daemon_cancellation)
      ~f:Cancellation.Source.cancel;
    decr_daemons t [@nontail])
;;

module Task_handle = struct
  type ('a : value_or_null) inner =
    { scope : 'a t
    ; mutable am_daemon : bool [@atomic]
    }

  type ('a : value_or_null) t = { inner : 'a inner @@ aliased contended } [@@unboxed]

  let into_scope { inner = { scope; _ } } = scope

  let become_daemon { inner = { scope; _ } as inner } =
    Live.incr [%atomic.loc scope.inner.daemons_count];
    Atomic.Loc.set [%atomic.loc inner.am_daemon] true;
    decr_tasks scope;
    #(scope, scope.inner.daemon_cancellation)
  ;;
end

module Token = struct
  type nonrec ('a : value_or_null) t = 'a t aliased many

  let use { many = { aliased = t } } ~f =
    let task_handle = stack_ { Task_handle.scope = t; am_daemon = false } in
    let[@inline] finish () =
      if task_handle.am_daemon then decr_daemons t else decr_tasks t
    in
    match (f [@inlined hint]) t.inner.terminator { Task_handle.inner = task_handle } with
    | res ->
      finish ();
      res
    | exception exn ->
      let bt = Backtrace.Exn.most_recent () in
      raised t exn bt;
      finish () [@nontail]
  ;;

  let drop { many = { aliased = t } } = decr_tasks t
end

let globalize { inner } = { inner }

let add (t @ local) : _ Token.t @ unique =
  Live.incr [%atomic.loc t.inner.tasks_count];
  { many = { aliased = globalize t } }
;;

let failure t = Atomic.Loc.get [%atomic.loc t.inner.failure]

let finish w t ~trigger ~finished =
  decr_tasks t;
  Await.await_never_terminated w finished;
  let _ : Trigger.Dropped_or_already_signalled.t = Trigger.drop trigger in
  Terminator.Expert.check_clean_and_close t.inner.terminator;
  Or_null.iter
    (Atomic.Loc.get [%atomic.loc t.inner.failure])
    ~f:(fun (exn, bt) -> Exn.raise_with_original_backtrace exn bt) [@nontail]
;;

let with_ await context ~f =
  (* For performance reasons we intentionally do not use the [with_] functions of
     [Terminator] nor [Cancellation] here as that would result in having three nested
     [match _ with exception _] blocks and we only need one. *)
  let finished = Trigger.create () in
  let child_terminator = Terminator.Expert.create () in
  let child_terminator_source =
    { aliased_many = Or_null.unsafe_value (Terminator.source child_terminator) }
  in
  let terminate { aliased_many } = Terminator.Source.terminate aliased_many in
  let daemon_cancellation = Cancellation.Expert.create () in
  let trigger = Trigger.create_with_action ~f:terminate child_terminator_source in
  (match Terminator.add_trigger (Await.terminator await) (Trigger.source trigger) with
   | Attached | Signaled -> ()
   | Terminated -> terminate child_terminator_source);
  let t @ local =
    { inner =
        { tasks_count = Live.one
        ; daemons_count = Live.one
        ; finished = Trigger.source finished
        ; daemon_cancellation = Cancellation.Expert.globalize daemon_cancellation
        ; failure = Null
        ; context
        ; terminator = child_terminator
        }
    }
  in
  match f (Await.with_terminator await child_terminator) t with
  | result ->
    finish await t ~trigger ~finished;
    result
  | exception exn ->
    let bt = Backtrace.Exn.most_recent () in
    raised t exn bt;
    finish await t ~trigger ~finished;
    Exn.raise_with_original_backtrace exn bt
;;

let%template with_capability
  ({ await; capability } : (_ Capability.t[@kind k]))
  context
  ~f
  =
  with_ await context ~f:(fun [@inline] await s ->
    (f [@inlined hint]) ({ await; capability } : (_ Capability.t[@kind k])) s [@nontail])
  [@nontail]
[@@mode p = (portable, nonportable)]
[@@kind k = (value_or_null, value_or_null & value_or_null)]
;;

module Expert = struct
  let create_global_with_trigger context ~finished =
    let t =
      { inner =
          { tasks_count = Live.one
          ; finished
          ; daemons_count = Live.one
          ; daemon_cancellation = Cancellation.never
          ; failure = Null
          ; context
          ; terminator = Terminator.Expert.create ()
          }
      }
    in
    let _ : _ =
      Terminator.add_trigger
        t.inner.terminator
        (Trigger.source
           (Trigger.create_with_action
              ~f:(fun { many = { aliased = t } } -> decr_tasks t)
              { many = { aliased = t } }))
    in
    t
  ;;

  let create_global context ~on_exit =
    let finished = Trigger.create () in
    let t = create_global_with_trigger context ~finished:(Trigger.source finished) in
    let _ : _ =
      Trigger.on_signal
        finished
        ~f:(fun { many = { aliased = t } } -> on_exit t (failure t))
        { many = { aliased = t } }
    in
    t
  ;;
end
