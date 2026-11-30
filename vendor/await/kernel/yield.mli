@@ portable

(** Abstraction implementation of cooperatively yielding to the scheduler.

    Operations that run long computations and might want to yield to a scheduler take a
    [t] that provides an implementation of yielding for them to use.

    Internally, a {!Yield.t} is just a {!Sync.t}, but code which only yields and does not
    block can take a {!Yield.t} as a parameter to promise that it will not block. *)

(** Represents the capability to cooperatively yield to the scheduler. *)
type t : value mod contended non_float portable

(** [of_sync sync] is an implementation of yielding based on [sync] *)
val of_sync : Sync.t @ local -> t @ local

(** [yield t] uses [t] to yield to the scheduler *)
val yield : t @ local -> unit

(** [no_op] is a [Yield.t] for which yielding does nothing.

    This is useful for cases in which you have some generic long running function which
    you would like to cooperatively yield when running on a cooperative scheduler (such as
    async) but not yield at all when running in a preemptive scheduler (such as a
    dedicated systhread). *)
val no_op : t

(** [yield_every y ~n] is a [Yield.t] that yields using [y] every [n] times {!yield} is
    called, and does nothing the rest of the time. This is useful for improving fairness
    on cooperative schedulers in circumstances where you don't have good control of the
    batch size.

    [yield_every] raises if [n <= 0].

    See the library [yield_timer_direct] for a clock-based approach to improving fairness
    by yielding periodically. It is useful in circumstances where the cost of iterations
    varies a lot. *)
val yield_every : t @ local -> n:int -> t @ local
