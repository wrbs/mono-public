open Base
open Await_kernel

module type%template
  [@mode f = (forkable, unforkable), y = (yielding, unyielding)]
  S = sig
  (** A poisonable and freezable multiple readers, single writer lock. *)

  [@@@implicit_kind: ('a : value_or_null)]

  (** [k t] is the type of a read/write lock protecting the contents of the [k] capsule. *)
  type 'k t : sync_data

  (** {1 Creating a reader-writer lock} *)

  (** [create k] creates a new reader-writer lock for the capsule ['k] associated with
      [k], consuming the key itself.

      The optional [padded] argument specifies whether to pad the data structure to avoid
      false sharing. See {!Atomic.make} for a longer explanation. *)
  val create : ?padded:bool @ local -> 'k Capsule.Prim.Key.t @ unique -> 'k t

  (** {1 Poisoning as a signal} *)

  (** [is_poisoned t] is [true] if the reader-writer lock [t] is poisoned. *)
  val is_poisoned : 'k t @ local -> bool

  (** [is_frozen t] is [true] if the reader-writer lock [t] is frozen. *)
  val is_frozen : 'k t @ local -> bool

  (** {1 Executing critical sections} *)

  type capability : any
  type 'k access : any
  type 'k password : any
  type 'k password_shared : any
  type 'k key : any
  type ('k, 'cw) condition : any

  (** {2 With [Access]} *)

  (** {3 Shared by readers} *)

  (** [with_access_shared capability t ~f] acquires [t] for reading, runs [f] with shared
      access to the associated capsule, then releases [t]. If [t] is locked for writing
      then uses [capability] to wait until it is unlocked. If [capability: Sync.t] it is
      passed to [f] to allow further use of synchronization primitives.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_access_shared
    :  capability @ local
    -> 'k t @ local
    -> f:('k access @ local shared -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a @ contended once portable unique

  (** [with_access_shared_freezing capability t ~f] is
      [with_access_shared capability t ~f], but freezes [t] if [f] raises an uncaught
      exception. *)
  val with_access_shared_freezing
    :  capability @ local
    -> 'k t @ local
    -> f:('k access @ local shared -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a @ contended once portable unique

  (** [try_with_access_shared t ~f] attempts to acquire [t] for reading without blocking.
      If successful, it runs [f] as [with_access_shared] would, but without taking a
      capability because no waiting is needed. Otherwise, it is [Would_block]. *)
  val try_with_access_shared
    :  'k t @ local
    -> f:('k Capsule.Access.t @ shared -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a Or_would_block.t @ contended once portable unique

  (** [try_with_access_shared_freezing t ~f] is [try_with_access_shared t ~f], but freezes
      [t] if [f] raises an uncaught exception. *)
  val try_with_access_shared_freezing
    :  'k t @ local
    -> f:('k Capsule.Access.t @ shared -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a Or_would_block.t @ contended once portable unique

  (** [with_access_shared_or_cancel capability c t ~f] is
      [Completed (with_access_shared capability t ~f)] if [c] is not canceled, otherwise
      it is [Canceled]. *)
  val with_access_shared_or_cancel
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k access @ local shared -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a Or_canceled.t @ contended once portable unique

  (** [with_access_shared_or_cancel_freezing capability c t ~f] is
      [with_access_shared_or_cancel capability c t ~f], but freezes [t] if [f] raises an
      uncaught exception. *)
  val with_access_shared_or_cancel_freezing
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k access @ local shared -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a Or_canceled.t @ contended once portable unique

  (** {3 Uncontended for a writer} *)

  (** [with_access capability t ~f] acquires [t] for writing, runs [f] within the
      associated capsule, then releases [t]. If [t] is locked then uses [capability] to
      wait until it is unlocked. If [capability: Sync.t] it is passed to [f] to allow
      further use of synchronization primitives.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Frozen if [t] cannot be acquired for writing because it is frozen.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_access
    :  capability @ local
    -> 'k t @ local
    -> f:('k access @ local -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a @ contended once portable unique

  (** [with_access_poisoning capability t ~f] is [with_access capability t ~f], but
      poisons [t] if [f] raises an uncaught exception. *)
  val with_access_poisoning
    :  capability @ local
    -> 'k t @ local
    -> f:('k access @ local -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a @ contended once portable unique

  (** [try_with_access t ~f] attempts to acquire [t] for writing without blocking. If
      successful, it runs [f] as [with_access] would, but without taking a capability
      because no waiting is needed. Otherwise, it is [Would_block]. *)
  val try_with_access
    :  'k t @ local
    -> f:('k Capsule.Access.t -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a Or_would_block.t @ contended once portable unique

  (** [try_with_access_poisoning t ~f] is [try_with_access t ~f], but poisons [t] if [f]
      raises an uncaught exception. *)
  val try_with_access_poisoning
    :  'k t @ local
    -> f:('k Capsule.Access.t -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a Or_would_block.t @ contended once portable unique

  (** [with_access_or_cancel capability c t ~f] is
      [Completed (with_access capability t ~f)] if [c] is not canceled, otherwise it is
      [Canceled]. *)
  val with_access_or_cancel
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k access @ local -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a Or_canceled.t @ contended once portable unique

  (** [with_access_or_cancel_poisoning capability c t ~f] is
      [with_access_or_cancel capability c t ~f], but poisons [t] if [f] raises an uncaught
      exception. *)
  val with_access_or_cancel_poisoning
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k access @ local -> 'a @ contended once portable unique)
       @ local once portable y
    -> 'a Or_canceled.t @ contended once portable unique

  (** {2 With a local [Password]} *)

  (** {3 [Password.Shared] by readers} *)

  (** [with_password_shared capability t ~f] acquires [t], runs [f] with permission to
      access the associated capsule, then releases [t]. If [t] is locked then uses
      [capability] to wait until it is unlocked. If [capability: Sync.t] it is passed to
      [f] to allow further use of synchronization primitives.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_password_shared
    :  capability @ local
    -> 'k t @ local
    -> f:('k password_shared @ f local -> 'a @ unique) @ local once y
    -> 'a @ unique

  (** [with_password_shared_freezing capability t ~f] is
      [with_password_shared capability t ~f], but freezes [t] if [f] raises an uncaught
      exception. *)
  val with_password_shared_freezing
    :  capability @ local
    -> 'k t @ local
    -> f:('k password_shared @ f local -> 'a @ unique) @ local once y
    -> 'a @ unique

  (** [try_with_password_shared t ~f] attempts to acquire [t] for reading without
      blocking. If successful, it runs [f] as [with_password_shared] would, but without
      taking a capability because no waiting is needed. Otherwise, it is [Would_block]. *)
  val try_with_password_shared
    :  'k t @ local
    -> f:('k Capsule.Prim.Password.Shared.t @ forkable local -> 'a @ unique)
       @ local once y
    -> 'a Or_would_block.t @ unique

  (** [try_with_password_shared_freezing t ~f] is [try_with_password_shared t ~f], but
      freezes [t] if [f] raises an uncaught exception. *)
  val try_with_password_shared_freezing
    :  'k t @ local
    -> f:('k Capsule.Prim.Password.Shared.t @ forkable local -> 'a @ unique)
       @ local once y
    -> 'a Or_would_block.t @ unique

  (** [with_password_shared_or_cancel capability c t ~f] is
      [Completed (with_password_shared capability t ~f)] if [c] is not canceled, otherwise
      it is [Canceled]. *)
  val with_password_shared_or_cancel
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k password_shared @ f local -> 'a @ unique) @ local once y
    -> 'a Or_canceled.t @ unique

  (** [with_password_shared_or_cancel_freezing capability c t ~f] is
      [with_password_shared_or_cancel capability t ~f], but freezes [t] if [f] raises an
      uncaught exception. *)
  val with_password_shared_or_cancel_freezing
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k password_shared @ f local -> 'a @ unique) @ local once y
    -> 'a Or_canceled.t @ unique

  (** {3 [Password] for a writer} *)

  (** [with_password capability t ~f] acquires [t], runs [f] with permission to access the
      associated capsule, then releases [t]. If [t] is locked then uses [w] to wait until
      it is unlocked. If [capability: Sync.t] it is passed to [f] to allow further use of
      synchronization primitives.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Frozen if [t] cannot be acquired for writing because it is frozen.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_password
    :  capability @ local
    -> 'k t @ local
    -> f:('k password @ local -> 'a @ unique) @ local once y
    -> 'a @ unique

  (** [with_password_poisoning capability t ~f] is [with_password capability t ~f], but
      poisons [t] if [f] raises an uncaught exception. *)
  val with_password_poisoning
    :  capability @ local
    -> 'k t @ local
    -> f:('k password @ local -> 'a @ unique) @ local once y
    -> 'a @ unique

  (** [try_with_password t ~f] attempts to acquire [t] for writing without blocking. If
      successful, it runs [f] as [with_password] would, but without taking a capability
      because no waiting is needed. Otherwise, it is [Would_block]. *)
  val try_with_password
    :  'k t @ local
    -> f:('k Capsule.Prim.Password.t @ local -> 'a @ unique) @ local once y
    -> 'a Or_would_block.t @ unique

  (** [try_with_password_poisoning t ~f] is [try_with_password t ~f], but poisons [t] if
      [f] raises an uncaught exception. *)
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
      [with_password_or_cancel capability c t ~f], but poisons [t] if [f] raises an
      uncaught exception. *)
  val with_password_or_cancel_poisoning
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k password @ local -> 'a @ unique) @ local once y
    -> 'a Or_canceled.t @ unique

  (** {2 With a [Key]} *)

  [%%template:
  [@@@mode.default l = (global, local)]

  (** [with_key_poisoning capability t ~f] locks [t] for writing and runs [f], providing
      it a key for ['k] uniquely. If [t] is locked for reading or writing, then [with_key]
      uses [capability] to wait until it is unlocked. If [capability: Sync.t] it is passed
      to [f] to allow further use of synchronization primitives.

      There is no non-poisoning version of this function, because you must return the key
      back (to avoid leaking it via an exception).

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Frozen if [t] cannot be acquired for writing because it is frozen.
      @raise Terminated if [capability: Await.t] is terminated before [t] is acquired. *)
  val with_key_poisoning
    :  capability @ local
    -> 'k t @ local
    -> f:('k key @ local unique -> #('a * 'k Capsule.Prim.Key.t) @ l once unique)
       @ local once y
    -> 'a @ l once unique

  (** [try_with_key_poisoning t ~f] attempts to acquire [t] for writing without blocking.
      If successful, it runs [f] as [with_key_poisoning] would, but without taking a
      capability because no waiting is needed. Otherwise, it is [Would_block]. *)
  val try_with_key_poisoning
    :  'k t @ local
    -> f:('k Capsule.Prim.Key.t @ unique -> #('a * 'k Capsule.Prim.Key.t) @ l once unique)
       @ local once y
    -> 'a Or_would_block.t @ l once unique

  (** [with_key_or_cancel_poisoning capability c t ~f] is
      [with_key_or_cancel capability c t ~f], but poisons [t] if [f] raises an uncaught
      exception. *)
  val with_key_or_cancel_poisoning
    :  capability @ local
    -> Cancellation.t @ local
    -> 'k t @ local
    -> f:('k key @ local unique -> #('a * 'k Capsule.Prim.Key.t) @ l once unique)
       @ local once y
    -> 'a Or_canceled.t @ l once unique]

  (** {4 And waiting for a [Condition]} *)

  module Condition : Condition_intf.S with type 'k lock := 'k t (** @open *)

  [%%template:
  [@@@mode.default l = (global, local)]

  (** [with_key_and_condition_wait_poisoning await t ~f] locks [t] and runs [f], providing
      it with a key for ['k] uniquely and a ['k Condition.Wait.t] which provides the
      ability to temporarily unlock [t] and wait on an associated ['k Condition.t]. Since
      waiting on a condition variable can delay for an unbounded period of time, this
      requires an [Await.t], even for a [Sync] mutex, but only passes a [Sync.t] to the
      callback. To recover the original [Await.t] during the execution of [f], you can use
      {!Condition.Wait.release_temporarily}.

      The lock is only poisoned if [f] raises {i while the lock held}; if waiting on a
      condition variable is terminated or if the callback passed to
      {!Condition.Wait.release_temporarily} raises, the lock will not be poisoned.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [w] is terminated before the mutex is acquired. *)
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

  (** {4 And poisoning indefinitely} *)

  (** [poison t key] poisons the rwlock associated with the [key].

      Note that poisoning a rwlock does not signal waiters on associated {{!Condition}
      condition variables}. *)
  val poison
    :  'k t @ local
    -> 'k Capsule.Prim.Key.t @ unique
    -> 'k Capsule.Prim.Key.t @ unique

  (**/**)

  module For_testing : sig
    (** [is_exclusive t] determines whether the rwlock [t] is acquired exclusively. *)
    val is_exclusive : 'k t @ local -> bool

    (** [is_shared t] determines whether the rwlock [t] is acquired for reading. *)
    val is_shared : 'k t @ local -> bool

    (** [length t] returns an upper bound on the length of the internal queue of awaiters
        for testing purposes. *)
    val length : 'k t @ local -> int
  end
end

module type Sync = sig @@ portable
  (** A poisonable and freezable multiple readers, single writer lock that can only be
      held for a bounded period of time. *)

  include
    S
    [@mode unforkable unyielding]
    with type capability := Sync.t
    with type 'k access := #(Sync.t * 'k Capsule.Access.t)
    with type 'k password := #(Sync.t * 'k Capsule.Prim.Password.t)
    with type 'k password_shared :=
      #(Sync.t
       * ('k Capsule.Prim.Password.Shared.t Modes.t[@kind void] [@modality forkable]))
    with type 'k key := #(Sync.t * 'k Capsule.Prim.Key.t)
    with type ('k, 'cw) condition := #(Sync.t * 'cw * 'k Capsule.Prim.Key.t)
  (** @inline *)
end

module type Await = sig @@ portable
  (** A poisonable and freezable multiple readers, single writer lock that can be acquired
      for an unbounded period of time. *)

  [@@@implicit_kind: ('a : value_or_null)]

  include
    S
    [@mode forkable yielding]
    with type capability := Await.t
    with type 'k access := 'k Capsule.Access.t
    with type 'k password := 'k Capsule.Prim.Password.t
    with type 'k password_shared := 'k Capsule.Prim.Password.Shared.t
    with type 'k key := 'k Capsule.Prim.Key.t
    with type ('k, 'cw) condition := #('cw * 'k Capsule.Prim.Key.t)
  (** @inline *)

  (** {2 With arbitrary dynamic scope} *)

  (** {3 For readers} *)

  module Shared_guard : sig
    (** ['k Rwlock.Shared_guard.t] represents a reader-writer locked that is locked
        non-exclusively for reading. It morally contains a
        [Capsule.Prim.Key.t @@ aliased], but also has a finalizer that freezes the lock if
        the guard is garbage collected without being passed to {!Shared_guard.release}. *)
    type 'k t : value mod contended portable

    (** [with_key guard ~f] runs [f], providing it an aliased key for ['k], and returns
        the result of [f] together with the shared guard. *)
    val with_key
      :  'k t @ unique
      -> f:('k Capsule.Prim.Key.t -> 'a @ once unique) @ local once
      -> 'a * 'k t @ once unique

    (** [with_password g ~f] runs [f], providing it a shared password for ['k], and
        returns the result of [f] together with the shared guard. *)
    val with_password
      :  'k t @ unique
      -> f:('k Capsule.Prim.Password.Shared.t @ forkable local -> 'a @ unique)
         @ local once
      -> 'a * 'k t @ unique

    (** [access g ~f] runs [f], providing it shared access to the capsule ['k], and
        returns the result of [f] together with the shared guard. *)
    val access
      :  'k t @ unique
      -> f:('k Capsule.Access.t @ shared -> 'a @ contended once portable unique)
         @ local once portable
      -> 'a * 'k t @ contended once portable unique

    (** [release guard] releases the read lock *)
    val release : 'k t @ unique -> unit

    (** [freeze guard] marks the lock protected by the read guard [guard] as frozen,
        preventing later attempts to acquire it for writing, and returns an aliased key to
        the capsule. *)
    val freeze : 'k t @ unique -> 'k Capsule.Prim.Key.t
  end

  (** [acquire_shared await t] acquires [t] for reading and returns a {!Shared_guard.t}
      for the lock. If [t] is already locked for writing, [acquire_shared] uses [await] to
      block until it is only locked for reading.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated if [await] is terminated before the lock is acquired. *)
  val acquire_shared : Await.t @ local -> 'k t -> 'k Shared_guard.t @ unique

  (** [try_acquire_shared t] attempts to acquire [t] for reading without blocking, and
      does not take an [Await.t] because no waiting is needed. It is [Would_block] if [t]
      is locked for writing.

      @raise Poisoned if [t] cannot be acquired because it is poisoned. *)
  val try_acquire_shared : 'k t -> 'k Shared_guard.t Or_would_block.t @ unique

  (** [acquire_shared_or_cancel await c t] is [Completed (acquire_shared await t)] if [c]
      is not canceled, otherwise it is [Canceled].

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Terminated
        if [await] is terminated before the lock is acquired, even if [c] is canceled. *)
  val acquire_shared_or_cancel
    :  Await.t @ local
    -> Cancellation.t @ local
    -> 'k t
    -> 'k Shared_guard.t Or_canceled.t @ unique

  (** {3 For a writer} *)

  module Guard : sig
    (** ['k Rwlock.Guard.t] represents a reader-writer lock that is locked exclusively for
        writing. It morally contains a {!Capsule.Prim.Key.t}, but also has a finalizer
        that poisons the lock if the guard is garbage collected without being passed to
        {!Guard.release}. *)
    type 'k t : value mod contended portable

    (** [with_key t ~f] runs [f], providing it a key for ['k] uniquely. *)
    val with_key
      :  'k t @ unique
      -> f:('k Capsule.Prim.Key.t @ unique -> #('a * 'k Capsule.Prim.Key.t) @ once unique)
         @ local once
      -> 'a * 'k t @ once unique

    (** [with_password g ~f] runs [f], providing it a password for ['k], and returns the
        result of [f] together with the guard. *)
    val with_password
      :  'k t @ unique
      -> f:('k Capsule.Prim.Password.t @ local -> 'a @ unique) @ local once
      -> 'a * 'k t @ unique

    (** [access g ~f] runs [f], providing it access to the capsule ['k], and returns the
        result of [f] together with the guard. *)
    val access
      :  'k t @ unique
      -> f:('k Capsule.Access.t -> 'a @ contended once portable unique)
         @ local once portable
      -> 'a * 'k t @ contended once portable unique

    (** [release guard] releases the lock protected by [guard], consuming the guard. *)
    val release : 'k t @ unique -> unit

    (** [poison guard] poisons the lock protected by [guard], consuming the guard and
        returning the key to the protected capsule. *)
    val poison : 'k t @ unique -> 'k Capsule.Prim.Key.t @ unique

    (** [downgrade guard] downgrades the write guard [guard] to a read guard. *)
    val downgrade : 'k t @ unique -> 'k Shared_guard.t @ unique
  end

  (** [acquire await t] acquires [t] for writing and returns a {!Write_guard.t} for the
      lock. If [t] is already locked for reading or writing, [acquire] uses [await] to
      block until it is unlocked.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Frozen if [t] cannot be acquired for writing because it is frozen.
      @raise Terminated if [await] is terminated before the lock is acquired. *)
  val acquire : Await.t @ local -> 'k t -> 'k Guard.t @ unique

  (** [try_acquire t] attempts to acquire [t] for writing without blocking, and does not
      take an [Await.t] because no waiting is needed. It is [Would_block] if [t] is
      locked.

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Frozen if [t] cannot be acquired for writing because it is frozen. *)
  val try_acquire : 'k t -> 'k Guard.t Or_would_block.t @ unique

  (** [acquire_or_cancel await c t] is [Completed (acquire await t)] if [c] is not
      canceled, otherwise it is [Canceled].

      @raise Poisoned if [t] cannot be acquired because it is poisoned.
      @raise Frozen if [t] cannot be acquired for writing because it is frozen.
      @raise Terminated
        if [await] is terminated before the lock is acquired, even if [c] is canceled. *)
  val acquire_or_cancel
    :  Await.t @ local
    -> Cancellation.t @ local
    -> 'k t
    -> 'k Guard.t Or_canceled.t @ unique
end

module type Rwlock = sig @@ portable
  module Sync : Sync
  module Await : Await
end
