module type Prim = sig @@ portable
  open Import

  type t : sync_data

  [@@@implicit_kind: ('r : value_or_null)]

  val create : ?padded:bool @ local -> unit @ local -> t

  (* *)

  val acquire : Await.t @ local -> t @ local -> unit

  val acquire_or_cancel
    :  Await.t @ local
    -> Cancellation.t @ local
    -> t @ local
    -> unit Or_canceled.t

  val try_acquire : t @ local -> bool

  (* *)

  val release : t @ local -> unit
  val release_and_reraise : exn -> t @ local -> 'r @ portable unique

  (* *)

  val poison : t @ local -> unit
  val poison_and_reraise : exn -> t @ local -> 'r @ portable unique

  (* *)

  val is_poisoned : t @ local -> bool
  val is_locked : t @ local -> bool

  module For_testing : sig
    val is_exclusive : t @ local -> bool
    val length : t @ local -> int
  end
end

module type%template [@mode y = (yielding, unyielding)] S = sig @@ portable
  open Await_kernel

  [@@@implicit_kind: ('a : value_or_null) * ('r : value_or_null)]

  (** [k t] is the type of a mutex protecting the contents of the [k] capsule. *)
  type 'k t : sync_data

  (** {1 Creating a mutex} *)

  (** [create k] creates a new mutex for the capsule ['k] associated with [k], consuming
      the key itself.

      The optional [padded] argument specifies whether to pad the data structure to avoid
      false sharing. See {!Atomic.make} for a longer explanation. *)
  val create : ?padded:bool @ local -> 'k Capsule.Prim.Key.t @ unique -> 'k t

  (** {1 Poisoning as a signal} *)

  (** [is_poisoned t] determines whether the mutex [t] is poisoned. *)
  val is_poisoned : 'k t @ local -> bool

  (** [is_locked t] determines whether the mutex [t] is locked. *)
  val is_locked : 'k t @ local -> bool

  (** [poison_unacquired t] poisons [t] without acquiring it. Does nothing if [t] is
      already poisoned.

      Note that this can render the capsule associated with [t] innaccessible, since it
      potentially destroys the associated key.

      Note that poisoning a mutex does not signal waiters on associated {{!Condition}
      condition variables}. *)
  val poison_unacquired : 'k t @ local -> unit

  (** {1 Executing critical sections} *)

  (** The local capability type that is required to acquire the mutex. This is either
      [Await.t] or [Sync.t] *)
  type capability : any

  type 'k access : any
  type 'k password : any
  type 'k key : any
  type ('k, 'cw) condition : any

  (** {2 With unwrapped [Data]} *)

  [%%template:
  [@@@mode.default l = (local, global)]

  (** [with_data capability t data ~f] acquires [t], runs [f] with the [data] unwrapped,
      then releases [t]. If [t] is locked then uses [capability] to wait until it is
      unlocked.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_data
    :  capability @ local
    -> 'k t @ local
    -> ('a_nn, 'k) Capsule.Prim.Data.t
    -> f:('a_nn -> 'r @ contended l once portable unique) @ local once portable y
    -> 'r @ contended l once portable unique]

  (** {2 With [Scoped] access to [Data]} *)

  (** [with_scoped capability t data ~f] acquires [t], runs [f] with the [data]
      {{!Capsule.Scoped} scoped}, then releases [t]. If [t] is locked then uses
      [capability] to wait until it is unlocked.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_scoped
    :  capability @ local
    -> 'k t @ local
    -> ('a_nn, 'k) Capsule.Prim.Data.t
    -> f:('a_nn Capsule.Scoped.t @ local -> 'r @ unique) @ local once y
    -> 'r @ unique

  (** {2 With uncontended [Access]} *)

  [%%template:
  [@@@mode.default l = (local, global)]

  (** [with_access capability t ~f] acquires [t], runs [f] within the associated capsule,
      then releases [t]. If [t] is locked then uses [capability] to wait until it is
      unlocked. If [capability: Sync.t] it is passed to [f] to allow further use of
      synchronization primitives.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_access
    :  capability @ local
    -> 'k t @ local
    -> f:('k access @ local -> 'a @ contended l once portable unique)
       @ local once portable y
    -> 'a @ contended l once portable unique

  (** [try_with_access capability ~f] is like {!with_access}, but returns [Would_block] if
      [t] is currently locked. *)
  val try_with_access
    :  'k t @ local
    -> f:('k Capsule.Access.t -> 'a @ contended l once portable unique)
       @ local once portable y
    -> 'a Or_would_block.t @ contended l once portable unique

  (** [with_access_poisoning capability t ~f] acquires [t], runs [f] within the associated
      capsule, then releases [t]. If [t] is locked then uses [s] to wait until it is
      unlocked. If [capability: Sync.t] it is passed to [f] to allow further use of
      synchronization primitives.

      Poisons [t] if [f] raises an uncaught exception.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_access_poisoning
    :  capability @ local
    -> 'k t @ local
    -> f:('k access @ local -> 'a @ contended l once portable unique)
       @ local once portable y
    -> 'a @ contended l once portable unique

  (** [try_with_access_poisoning t ~f] is like {!with_access_poisoning}, but returns
      [Would_block] if [t] is currently locked. *)
  val try_with_access_poisoning
    :  'k t @ local
    -> f:('k Capsule.Access.t -> 'a @ contended l once portable unique)
       @ local once portable y
    -> 'a Or_would_block.t @ contended l once portable unique

  (** [with_access_or_cancel capability c t ~f] is
      [Completed (with_access capability t ~f)] if [c] is not canceled, otherwise it is
      [Canceled]. *)
  val with_access_or_cancel
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k access @ local -> 'a @ contended l once portable unique)
       @ local once portable y
    -> 'a Or_canceled.t @ contended l once portable unique

  (** [with_access_or_cancel_poisoning capability c t ~f] is
      [Completed (with_access_poisoning capability t ~f)] if [c] is not canceled,
      otherwise it is [Canceled].

      Poisons [t] if [f] raises an uncaught exception. *)
  val with_access_or_cancel_poisoning
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k access @ local -> 'a @ contended l once portable unique)
       @ local once portable y
    -> 'a Or_canceled.t @ contended l once portable unique]

  (** {2 With a local [Password]} *)

  (** [with_password capability t ~f] acquires [t], runs [f] with permission to access the
      associated capsule, then releases [t]. If [t] is locked then uses [s] to wait until
      it is unlocked. If [capability: Sync.t] it is passed to [f] to allow further use of
      synchronization primitives.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_password
    :  capability @ local
    -> 'k t @ local
    -> f:('k password @ local -> 'a @ unique) @ local once y
    -> 'a @ unique

  (** [try_with_password t ~f] is like {!with_password}, but returns [Would_block] if [t]
      is currently locked. *)
  val try_with_password
    :  'k t @ local
    -> f:('k Capsule.Prim.Password.t @ local -> 'a @ unique) @ local once y
    -> 'a Or_would_block.t @ unique

  (** [with_password_poisoning capability t ~f] acquires [t], runs [f] with permission to
      access the associated capsule, then releases [t]. If [t] is locked then uses [s] to
      wait until it is unlocked. If [capability: Sync.t] it is passed to [f] to allow
      further use of synchronization primitives.

      Poisons [t] if [f] raises an exception.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_password_poisoning
    :  capability @ local
    -> 'k t @ local
    -> f:('k password @ local -> 'a @ unique) @ local once y
    -> 'a @ unique

  (** [try_with_password_poisoning t ~f] is like {!with_password_poisoning}, but returns
      [Would_block] if [t] is currently locked. *)
  val try_with_password_poisoning
    :  'k t @ local
    -> f:('k Capsule.Prim.Password.t @ local -> 'a @ unique) @ local once y
    -> 'a Or_would_block.t @ unique

  (** [with_password_or_cancel capability c t ~f] is
      [Completed (with_password capability t ~f)] if [c] is not canceled, otherwise it is
      [Canceled]. *)
  val with_password_or_cancel
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k password @ local -> 'a @ unique) @ local once y
    -> 'a Or_canceled.t @ unique

  (** [with_password_or_cancel_poisoning capability c t ~f] is
      [Completed (with_password_poisoning capability t ~f)] if [c] is not canceled,
      otherwise it is [Canceled].

      Poisons [t] if [f] raises an exception. *)
  val with_password_or_cancel_poisoning
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k password @ local -> 'a @ unique) @ local once y
    -> 'a Or_canceled.t @ unique

  (** {2 With a unique [Key]} *)

  [%%template:
  [@@@mode.default l = (global, local)]

  (** [with_key_poisoning capability t ~f] locks [t] and runs [f], providing it a key for
      ['k] uniquely. If the function raises without returning the key back, the mutex is
      poisoned. If [t] is locked, then [with_key_poisoning] uses [s] to wait until it is
      unlocked. If [capability: Sync.t] it is passed to [f] to allow further use of
      synchronization primitives.

      There is no non-poisoning version of this function, because you must return the key
      back (to avoid leaking it via an exception).

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_key_poisoning
    :  capability @ local
    -> 'k t @ local
    -> f:('k key @ local unique -> #('a * 'k Capsule.Prim.Key.t) @ l once unique)
       @ local once y
    -> 'a @ l once unique

  (** [try_with_key t ~f] is like {!with_key}, but returns [Would_block] if [t] is
      currently locked. *)
  val try_with_key_poisoning
    :  'k t @ local
    -> f:('k Capsule.Prim.Key.t @ unique -> #('a * 'k Capsule.Prim.Key.t) @ l once unique)
       @ local once y
    -> 'a Or_would_block.t @ l once unique

  (** [with_key_or_cancel_poisoning capability c t ~f] is
      [Completed (with_key_poisoning capability t ~f)] if [c] is not canceled, otherwise
      it is [Canceled]. *)
  val with_key_or_cancel_poisoning
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k key @ local unique -> #('a * 'k Capsule.Prim.Key.t) @ l once unique)
       @ local once y
    -> 'a Or_canceled.t @ l once unique]

  (** {3 And waiting for a [Condition]} *)

  module Condition : Condition.S with type 'k lock := 'k t (** @open *)

  [%%template:
  [@@@mode.default l = (global, local)]

  (** [with_key_and_condition_wait_poisoning await t ~f] locks [t] and runs [f], providing
      it with a key for ['k] uniquely and a ['k Condition.Wait.t] which provides the
      ability to temporarily unlock [t] and wait on an associated ['k Condition.t].

      Since waiting on a condition variable can delay for an unbounded period of time,
      this requires an [Await.t], even for a [Sync] mutex, but only passes a [Sync.t] to
      the callback. To recover the original [Await.t] during the execution of [f], you can
      use {!Condition.Wait.release_temporarily}.

      The lock is only poisoned if [f] raises {i while the lock held}; if waiting on a
      condition variable is terminated or if the callback passed to
      {!Condition.Wait.release_temporarily} raises, the lock will not be poisoned.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [await] is terminated before the mutex is acquired. *)
  val with_key_and_condition_wait_poisoning
    :  Await.t @ local
    -> 'k t @ local
    -> f:
         (('k, 'k Condition.Wait.t) condition @ local unique
          -> #('a * 'k Capsule.Prim.Key.t) @ l once unique)
       @ local once y
    -> 'a @ l once unique

  (** [with_key_and_condition_wait_or_cancel_poisoining await c t ~f] is
      [Completed (with_key_and_condition_wait_poisoining await t ~f)] if [c] is not
      canceled, otherwise it is [Canceled]. *)
  val with_key_and_condition_wait_or_cancel_poisoning
    :  Await.t @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:
         (('k, 'k Condition.Wait.t) condition @ local unique
          -> #('a * 'k Capsule.Prim.Key.t) @ l once unique)
       @ local once y
    -> 'a Or_canceled.t @ l once unique]

  (** {3 And releasing temporarily} *)

  (** [release_temporarily capability t k ~f] releases [t], runs [f] without the mutex,
      reacquires [t] and returns the result of running [f] along with the [k].

      To obtain a key to pass to [release_temporarily], use {!with_key} or similar
      functions.

      @raise Poisoned if [t] cannot be reacquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val release_temporarily
    :  capability @ local
    -> 'k t @ local
    -> 'k Capsule.Prim.Key.t @ unique
    -> f:(unit -> 'a @ unique) @ local once
    -> #('a * 'k Capsule.Prim.Key.t) @ unique

  (** [release_temporarily_or_cancel capability c t k ~f] is
      [Completed (release_temporarily capability t k ~f)] if [c] is not canceled,
      otherwise it is [Canceled]. *)
  val release_temporarily_or_cancel
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> 'k Capsule.Prim.Key.t @ unique
    -> f:(unit -> 'a @ unique) @ local once unyielding
    -> (#('a * 'k Capsule.Prim.Key.t) Or_canceled.t[@kind value_or_null & void]) @ unique

  (** {3 And poisoning indefinitely} *)

  (** [poison t key] poisons the mutex associated with the [key]. *)
  val poison
    :  'k t @ local
    -> 'k Capsule.Prim.Key.t @ unique
    -> 'k Capsule.Prim.Key.t @ unique

  (** {2 Indefinitely through poisoning} *)

  (** [acquire_and_poison capability t] acquires [t] and then immediately poisons it,
      returning the key to the protected capsule.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val acquire_and_poison
    :  capability @ local
    -> 'k t @ local
    -> 'k Capsule.Prim.Key.t @ unique

  (** [acquire_and_poison_or_cancel capability c t] is
      [Completed (acquire_and_poison capability t)] if [c] is not canceled, otherwise it
      is [Canceled]. *)
  val acquire_and_poison_or_cancel
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> ('k Capsule.Prim.Key.t Or_canceled.t[@kind void]) @ unique

  (** [acquire_and_poison_as_owned capability t data] acquires [t] and then immediately
      poisons it, returning the [data] as an {{!Capsule.Owned} owned} capsule.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val acquire_and_poison_as_owned
    : ('a_ma : value mod aliased) 'k.
    capability @ local
    -> 'k t @ local
    -> ('a_ma, 'k) Capsule.Prim.Data.t @ unique
    -> 'a_ma Capsule.Owned.t @ unique

  (**/**)

  module For_testing : sig
    (** [is_exclusive t] determines whether the mutex [t] is locked. *)
    val is_exclusive : 'k t @ local -> bool

    (** [length t] returns an upper bound on the length of the internal queue of awaiters
        for testing purposes. *)
    val length : 'k t @ local -> int
  end
end

module type Sync = sig @@ portable
  open Await_kernel

  include
    S
    [@mode unyielding]
    with type capability := Sync.t
    with type 'k access := #(Sync.t * 'k Capsule.Access.t)
    with type 'k password := #(Sync.t * 'k Capsule.Prim.Password.t)
    with type 'k key := #(Sync.t * 'k Capsule.Prim.Key.t)
    with type ('k, 'cw) condition := #(Sync.t * 'cw * 'k Capsule.Prim.Key.t)
end

module type Await = sig @@ portable
  open Await_kernel

  [@@@implicit_kind: ('a : value_or_null)]

  include
    S
    [@mode yielding]
    with type capability := Await.t
    with type 'k access := 'k Capsule.Access.t
    with type 'k password := 'k Capsule.Prim.Password.t
    with type 'k key := 'k Capsule.Prim.Key.t
    with type ('k, 'cw) condition := #('cw * 'k Capsule.Prim.Key.t)

  (** {2 With arbitrary dynamic scope} *)

  module Guard : sig
    (** ['k Mutex.Guard.t] represents a locked mutex. It morally contains a
        {!Capsule.Prim.Key.t}, but also has a finalizer that poisons the mutex if it is
        garbage collected without {!release} being called. *)
    type 'k t : value mod contended many portable

    (** [with_key t ~f] runs [f], providing it a key for ['k] uniquely. If the function
        raises without returning the key back, the mutex is poisoned. *)
    val with_key
      :  'k t @ unique
      -> f:('k Capsule.Prim.Key.t @ unique -> #('a * 'k Capsule.Prim.Key.t) @ once unique)
         @ local once
      -> 'a * 'k t @ once unique

    (** [with_password g ~f] runs [f], providing it a password for ['k], and returns the
        result of [f] together with the guard.

        If [f] raises an exception, the mutex is poisoned, and the exception is reraised. *)
    val with_password
      :  'k t @ unique
      -> f:('k Capsule.Prim.Password.t @ local -> 'a @ unique) @ local once
      -> 'a * 'k t @ unique

    (** [access g ~f] runs [f], providing it access to the capsule ['k], and returns the
        result of [f] together with the guard.

        If [f] raises an exception, the mutex is poisoned, and the exception is reraised. *)
    val access
      :  'k t @ unique
      -> f:('k Capsule.Access.t -> 'a @ contended once portable unique)
         @ local once portable
      -> 'a * 'k t @ contended once portable unique

    (** [release guard] releases the mutex protected by [guard], consuming the guard. *)
    val release : 'k t @ unique -> unit

    (** [poison guard] poisons the mutex protected by [guard], consuming the guard and
        returning the key to the protected capsule.

        Note that poisoning a mutex does not signal waiters on associated {{!Condition}
        condition variables}. *)
    val poison : 'k t @ unique -> 'k Capsule.Prim.Key.t @ unique

    (** [is_poisoning guard] is [true] if [guard] will poison if its finalizer runs
        without [release] being called. *)
    val is_poisoning : 'k t @ local -> bool
  end

  (** [acquire await t] acquires [t] and returns a guard for the locked mutex. If [t] is
      locked, then acquire uses [await] to wait until it is unlocked.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [await] is terminated before the mutex is acquired. *)
  val acquire : Await.t @ local -> 'k t -> 'k Guard.t @ unique

  (** [acquire_or_cancel await c t] is [Completed (acquire await t)] if [c] is not
      canceled, otherwise it is [Canceled]. *)
  val acquire_or_cancel
    :  Await.t @ local
    -> Cancellation.t @ local
    -> 'k t
    -> 'k Guard.t Or_canceled.t @ unique

  (** [try_acquire t] is like {!acquire}, but returns [Would_block] if [t] is currently
      locked. *)
  val try_acquire : 'k t -> 'k Guard.t Or_would_block.t @ unique
end

module type Mutex_common = sig @@ portable
  module Make_sync (Prim : Prim) : Sync with type 'k t = Prim.t
  module Make_await (Prim : Prim) : Await with type 'k t = Prim.t
end

module type With_state = sig @@ portable
  (** Here is an example of a counter protected by a mutex embedded within an atomic
      location:

      {[
        module Mutex = Await.Sync.Mutex

        type t =
          | T :
              { mutable mutex : 'k Mutex.Loc.State.t [@atomic]
              ; state : (int ref, 'k) Capsule.Data.t
              }
              -> t

        let make (value : int) =
          let (P key) = Capsule.Prim.create () in
          T
            { mutex = Mutex.Loc.make key
            ; state = Capsule.Data.create (fun () -> ref value)
            }
        ;;

        let fetch_and_add sync (T t) delta =
          Mutex.Loc.with_access sync [%atomic.loc t.mutex] ~f:(fun #(_, access) : int ->
            let counter = Capsule.Data.unwrap ~access t.state in
            let value = !counter in
            counter := value + delta;
            value)
          [@nontail]
        ;;
      ]}

      Note the use of [[@atomic]] to specify an atomic location and [[%atomic.loc _]] to
      get a reference to the atomic location. *)

  module State : sig
    (** Internal state of a mutex location. *)

    (** ['k t] represents the state of a mutex location protecting the key to the capsule
        [k]. *)
    type 'k t : immediate

    (** ['a packed_with_data] has the state of a mutex paired with the [Data] sharing the
        same key. *)
    type 'a packed_with_data =
      | P : #('k t * ('a, 'k) Capsule.Prim.Data.t) -> 'a packed_with_data
    [@@unboxed]
  end

  (** [k t] is a reference to an atomic location holding the state of a mutex protecting
      the contents of the [k] capsule. *)
  type 'k t = 'k State.t Atomic.Loc.t

  (** {1 Initializing a mutex embedded within an atomic location} *)

  (** [make key] computes the initial state for a mutex location. *)
  val make : 'k Capsule.Prim.Key.t @ unique -> 'k State.t

  (** {2 From an [Owned] capsule} *)

  (** [of_owned owned] converts an owned capsule to a packed product of the initial state
      for a mutex location and the data sharing the same key.

      An example of using this to initialize a mutex in an atomic record field alongside
      the protected data from an owned capsule containing the data:
      {[
        module Mutex = Await.Await.Mutex

        type 'a t =
          | T :
              { mutable mutex : 'k Mutex.Loc.State.t [@atomic]
              ; data : ('a, 'k) Capsule.Prim.Data.t
              }
              -> 'a t

        let of_owned owned =
          let (P #(mutex, data)) = Mutex.Loc.of_owned owned in
          T { mutex; data }
        ;;

        let with_data await (T t) ~f =
          Mutex.Loc.with_data await [%atomic.loc t.mutex] t.data ~f
        ;;
      ]} *)
  val of_owned : 'a Capsule.Owned.t @ unique -> 'a State.packed_with_data @ unique
end

module type Sync_loc = sig @@ portable
  include With_state (** @inline *)

  include Sync with type 'k t := 'k t (** @inline *)
end

module type Await_loc = sig @@ portable
  include With_state (** @inline *)

  include Await with type 'k t := 'k t (** @inline *)
end

module type Mutex = sig @@ portable
  module Sync : sig
    (** A poisonable mutual exclusion lock that can only be held for a bounded period of
        time using {{!Await_kernel.Sync.t} [Sync.t]} for blocking. *)

    (** {1 Freestanding mutex} *)

    include Sync (** @inline *)

    (** {1 Mutex embedded within an atomic location} *)

    (** A poisonable single word mutual exclusion lock embedded within an atomic location. *)
    module Loc : Sync_loc
  end

  module Await : sig
    (** A poisonable mutual exclusion lock that can be held for an unbounded period of
        time using {{!Await_kernel.Await.t} [Await.t]} for blocking. *)

    (** {1 Freestanding mutex} *)

    include Await (** @inline *)

    (** {1 Mutex embedded within an atomic location} *)

    (** A poisonable single word mutual exclusion lock embedded within an atomic location. *)

    module Loc : Await_loc
  end
end
