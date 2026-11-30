@@ portable

open! Base

(** An atomic (mutable) reference to a value of type ['a].

    Atomic references mode cross both contention and portability, meaning they are always
    uncontended and always portable, regardless of the kind of the ['a] type parameter, or
    the mode of the atomic reference itself.

    - They are always uncontended because mutating an atomic reference happens
      {i atomically} - multiple fibers mutating the same atomic reference simultaneously
      do not cause a data race.

    - They are always portable because all the functions for creating or mutating an
      atomic reference require the ['a] argument to be provided at the portable mode

    For atomic integers, always mutate their value using one of the intrinsic operations
    ([fetch_and_add], [add], [sub], [logand], [logor], [logxor], [incr], or [decr]). For
    atomic references to complex structures, use [update] to atomically update the atomic.
    For example, to atomically add a value to a [Set]:

    {[
      open! Base
      open! Portable

      let atomically_add_to_set (set_atomic : Set.M(Int).t Atomic.t) value =
        Atomic.update set_atomic ~pure_f:(fun set -> Set.add set value)
      ;;
    ]} *)

module Compare_failed_or_set_here : sig
  (** The result of a call to [compare_and_set]. See the documentation of that function
      for more information. *)
  type t = Basement.Compare_failed_or_set_here.t =
    | Compare_failed
    | Set_here
  [@@deriving sexp_of ~stackify]
end

[@@@implicit_kind: ('a : value_or_null)]

type !'a t : value mod contended portable unyielding = 'a Basement.Portable_atomic.t

[%%rederive: type nonrec (!'a_mc : value mod contended) t = 'a_mc t [@@deriving sexp_of]]
[%%rederive: type nonrec (!'a_mp : value mod portable) t = 'a_mp t [@@deriving of_sexp]]

(** [make v] creates an atomic reference with initial value [v].

    The optional [padded] argument specifies whether or not the atomic reference should be
    padded to cache line size to avoid false sharing. When padded, i.e. [~padded:true], an
    atomic reference occupies 4-16x the memory of one allocated without padding. By
    default [padded] is [false].

    When a CPU core attempts to perform a write, it takes exclusive ownership of the
    entire cache line containing the memory location being written to. This means that
    accessing disjoint memory locations sharing a cache line when at least one of those
    accesses is a write is impossible. This is called false sharing. The cache coherence
    traffic due to repeated invalidations can quickly become very expensive.

    As a general guideline, it is typically beneficial to pad data structures that live
    for a long time and are frequently accessed by multiple CPU cores and frequently
    written to by at least one CPU core. *)
val make
  :  ?padded:bool (** default:[false] *) @ local
  -> 'a @ contended portable
  -> 'a t @ unique
  @@ stateless

(** [get r] gets the the current value of [r]. *)
external%template get
  :  ('a t[@local_opt]) @ r
  -> 'a @ contended portable r
  = "%atomic_load"
[@@mode r = (read_write, read)]

(** [set r v] sets the value of [r] to [v] *)
external set
  :  ('a t[@local_opt]) @ write
  -> 'a @ contended portable
  -> unit
  = "%atomic_set"

(** [exchange r v] sets the value of [r] to [v], and returns the previous value *)
external exchange
  :  ('a t[@local_opt])
  -> 'a @ contended portable
  -> 'a @ contended portable
  = "%atomic_exchange"

(** [compare_and_set r ~if_phys_equal_to ~replace_with] sets the new value of [r] to
    [replace_with] {i only} if its current value is physically equal to [if_phys_equal_to]
    -- the comparison and the set occur atomically. Returns [Set_here] if the value was
    set to [replace_with] by this call to [compare_and_set], or [Compare_failed] if the
    current value was not physically equal to [if_phys_equal_to] and hence the atomic
    reference was left unchanged. *)
external compare_and_set
  :  ('a t[@local_opt])
  -> if_phys_equal_to:'a @ contended
  -> replace_with:'a @ contended portable
  -> Compare_failed_or_set_here.t
  = "%atomic_cas"

(** [compare_exchange r ~if_phys_equal_to ~replace_with] sets the new value of [r] to
    [replace_with] only if its current value is physically equal to [if_phys_equal_to] --
    the comparison and the set occur atomically. Returns the previous value of [r], or the
    current (unchanged) value if the comparison failed. *)
external compare_exchange
  :  ('a t[@local_opt])
  -> if_phys_equal_to:'a @ contended
  -> replace_with:'a @ contended portable
  -> 'a @ contended portable
  = "%atomic_compare_exchange"

(** [update t ~pure_f] atomically updates [t] to be the result of [pure_f (get t)].
    [pure_f] may be called multiple times, so should be free of side effects. *)
val update
  :  'a t @ local
  -> pure_f:('a @ contended portable -> 'a @ contended portable) @ local
  -> unit

(** [get_and_update t ~pure_f] atomically updates [t] to be the result of
    [pure_f (get t)]. [pure_f] may be called multiple times, so should be free of side
    effects. Returns the old value. *)
val get_and_update
  :  'a t @ local
  -> pure_f:('a @ contended portable -> 'a @ contended portable) @ local
  -> 'a @ contended portable

(** [fetch_and_add r n] atomically increments the value of [r] by [n], and returns the
    previous value (before the increment). *)
external fetch_and_add : (int t[@local_opt]) -> int -> int = "%atomic_fetch_add"

(** [add r i] atomically adds [i] to the value of [r]. *)
external add : (int t[@local_opt]) -> int -> unit = "%atomic_add"

(** [sub r i] atomically subtracts [i] from the value of [r]. *)
external sub : (int t[@local_opt]) -> int -> unit = "%atomic_sub"

(** [logand r i] atomically bitwise-ands [i] onto [r]. *)
external logand : (int t[@local_opt]) @ write -> int -> unit = "%atomic_land"

(** [logor r i] atomically bitwise-ands [i] onto [r]. *)
external logor : (int t[@local_opt]) @ write -> int -> unit = "%atomic_lor"

(** [logxor r i] atomically bitwise-xors [i] onto [r]. *)
external logxor : (int t[@local_opt]) -> int -> unit = "%atomic_lxor"

(** [incr r] atomically increments the value of [r] by [1]. *)
val incr : int t @ local -> unit
[@@zero_alloc]

(** [decr r] atomically decrements the value of [r] by [1]. *)
val decr : int t @ local -> unit
[@@zero_alloc]

(** Operations on atomic lists *)
module List : sig
  type nonrec 'a t = 'a list t

  (** [push t a] atomically updates the atomic list [t] to have [a] as its first element. *)
  val push : 'a t @ local -> 'a @ contended portable -> unit

  (** [pop t] atomically removes and returns the first element of the atomic list [t], or
      returns [Null] if it is empty. *)
  val pop : 'a_nn t @ local -> 'a_nn Or_null.t @ contended portable

  (** [pop_opt t] is like [pop], but it returns an [option] instead of [or_null], making
      it usable with lists of [value_or_null] elements. *)
  val pop_opt : 'a t @ local -> 'a option @ contended portable

  (** [pop_exn t] is like [pop], but it raises an exception if the list is empty. *)
  val pop_exn : 'a t @ local -> 'a @ contended portable
end

(** Atomic "locations" *)
module Loc : sig
  [@@@implicit_kind: ('a : value_or_null mod contended portable)]

  (** A value of type ['a Atomic.Loc.t] represents an "atomic location" - a reference to
      an atomic mutable field within a record. They can be obtained using the
      [[%atomic.loc]] construct - for example, if you have a record like:

      {[
        type t =
          { name : string
          ; mutable count : int [@atomic]
          }
      ]}

      and a value [r : t], you can obtain an [Atomic.Loc.t] pointing to the [count] field
      with the expression [[%atomic.loc r.count]]. You can then use the functions in this
      module to perform atomic operations on that atomic field, for example:

      {[
        let incr_count (r : t) = Atomic.Loc.incr [%atomic.loc r.count]
      ]}

      The functions in this module mirror the functions on atomic refs in [Atomic], and
      the same guidance holds: if you have an atomic mutable field containing an integer,
      you should mutate it using the atomic operations on integers ([fetch_and_add],
      [add], [sub], [logand], [logor], [logxor], [incr], or [decr]). If you have an atomic
      mutable field of some other type, you should use [update] or [get_and_update]. *)
  type 'a t : mutable_data with 'a = 'a Stdlib.Atomic.Loc.t [@@deriving sexp_of]

  (** [get [%atomic.loc r.f]] gets the current value of [r.f]. *)
  external%template get : ('a t[@local_opt]) @ contended r -> 'a @ r = "%atomic_load_loc"
  [@@mode r = (read_write, read)]

  (** [set [%atomic.loc r.f] v] sets the value of [r.f] to [v].

      Use atomic operations, [update], or [get_and_update] instead of [get]ing the value,
      modifying it in-place, then [set]ing it *)
  external set : ('a t[@local_opt]) @ contended write -> 'a -> unit = "%atomic_set_loc"

  (** [exchange [%atomic.loc] r.f v] sets the value of [r.f] to [v], and returns the
      previous value *)
  external exchange : ('a t[@local_opt]) @ contended -> 'a -> 'a = "%atomic_exchange_loc"

  (** [compare_and_set [%atomic.loc r.f] ~if_phys_equal_to ~replace_with] sets the new
      value of [r.f] to [replace_with] {i only} if its current value is physically equal
      to [if_phys_equal_to] -- the comparison and the set occur atomically. Returns
      [Set_here] if the value was set to [replace_with] by this call to [compare_and_set],
      or [Compare_failed] if the current value was not physically equal to
      [if_phys_equal_to] and hence the atomic reference was left unchanged. *)
  external compare_and_set
    :  ('a t[@local_opt]) @ contended
    -> if_phys_equal_to:'a
    -> replace_with:'a
    -> Compare_failed_or_set_here.t
    = "%atomic_cas_loc"

  (** [compare_exchange [%atomic.loc r.f] ~if_phys_equal_to ~replace_with] sets the new
      value of [r.f] to [replace_with] only if its current value is physically equal to
      [if_phys_equal_to] -- the comparison and the set occur atomically. Returns the
      previous value of [r.f], or the current (unchanged) value if the comparison failed. *)
  external compare_exchange
    :  ('a t[@local_opt]) @ contended
    -> if_phys_equal_to:'a
    -> replace_with:'a
    -> 'a
    = "%atomic_compare_exchange_loc"

  (** [update t ~pure_f] atomically updates [t] to be the result of [pure_f (get t)].
      [pure_f] may be called multiple times, so should be free of side effects. *)
  val update : 'a t @ contended local -> pure_f:('a -> 'a) @ local -> unit

  (** [get_and_update t ~pure_f] atomically updates [t] to be the result of
      [pure_f (get t)]. [pure_f] may be called multiple times, so should be free of side
      effects. Returns the old value. *)
  val get_and_update : 'a t @ contended local -> pure_f:('a -> 'a) @ local -> 'a

  (** [fetch_and_add [%atomic.loc r.f] n] atomically increments the value of [r.f] by [n],
      and returns the previous value (before the increment). *)
  external fetch_and_add
    :  (int t[@local_opt]) @ contended
    -> int
    -> int
    = "%atomic_fetch_add_loc"

  (** [add [%atomic.loc r.f] i] atomically adds [i] to the value of [r.f] *)
  external add : (int t[@local_opt]) @ contended -> int -> unit = "%atomic_add_loc"

  (** [sub [%atomic.loc r.f] i] atomically subtracts [i] from the value of [r.f] *)
  external sub : (int t[@local_opt]) @ contended -> int -> unit = "%atomic_sub_loc"

  (** [logand [%atomic.loc r.f] i] atomically bitwise-ands [i] onto [r.f]. *)
  external logand
    :  (int t[@local_opt]) @ contended write
    -> int
    -> unit
    = "%atomic_land_loc"

  (** [logor [%atomic.loc r.f] i] atomically bitwise-ands [i] onto [r.f]. *)
  external logor
    :  (int t[@local_opt]) @ contended write
    -> int
    -> unit
    = "%atomic_lor_loc"

  (** [logxor [%atomic.loc r.f] i] atomically bitwise-xors [i] onto [r.f]. *)
  external logxor : (int t[@local_opt]) @ contended -> int -> unit = "%atomic_lxor_loc"

  (** [incr [%atomic.loc r.f]] atomically increments the value of [r.f] by [1]. *)
  val incr : int t @ contended local -> unit
  [@@zero_alloc]

  (** [decr [%atomic.loc r.f]] atomically decrements the value of [r.f] by [1]. *)
  val decr : int t @ contended local -> unit
  [@@zero_alloc]

  (** Operations on atomic locations containing lists *)
  module List : sig
    type nonrec 'a t = 'a list t

    (** [push t a] atomically updates the atomic list [t] to have [a] as its first
        element. *)
    val push : 'a t @ contended local -> 'a -> unit

    (** [pop t] atomically removes and returns the first element of the atomic list [t],
        or returns [Null] if it is empty. *)
    val pop : 'a_nn t @ contended local -> 'a_nn Or_null.t

    (** [pop_opt t] is like [pop], but it returns an [option] instead of [or_null], making
        it usable with lists of [value_or_null] elements. *)
    val pop_opt : 'a t @ contended local -> 'a option

    (** [pop_exn t] is like [pop], but it raises an exception if the list is empty. *)
    val pop_exn : 'a t @ contended local -> 'a
  end
end

val contents
  : ('a_mc : value_or_null mod contended).
  'a_mc t -> 'a_mc Basement.Stdlib_shim.Modes.Portable.t Loc.t @ contended
[@@ocaml.doc
  {| [contents t] is a [Loc.t] referring to the contents of the atomic ref [t] |}]

module Expert : sig
  (** Load the value referenced by the given atomic, without using any compiler or
      hardware fences.

      This is dubiously safe, and has no explicit semantics within the OCaml memory
      model - and may do the wrong thing entirely on backends with weak memory models such
      as ARM. Use with caution! *)
  val%template fenceless_get : 'a t @ local r -> 'a @ contended portable r
  [@@mode r = (read_write, read)] [@@zero_alloc]
end
