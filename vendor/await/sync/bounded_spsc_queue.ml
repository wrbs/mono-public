open! Base
open Await_kernel
open Portable_kernel

type 'a inner =
  { (* The first cache line is for the consumer. It has 7 fields, plus a header word *)
    mutable rd_index : int [@atomic]
  ; mutable rd_limit_cache : int
  ; rd_contents : 'a portended or_null array
  ; rd_capacity : int
  ; mutable wr_trigger : Trigger.Source.t [@atomic]
  ; _pad06 : int
  ; _pad07 : int
  ; (* The second cache line is for the producer. It has 8 fields: *)
    mutable wr_index : int [@atomic]
  ; mutable wr_limit_cache : int
  ; wr_contents : 'a portended or_null array
  ; wr_capacity : int
  ; mutable rd_trigger : Trigger.Source.t [@atomic]
  ; _pad13 : int
  ; _pad14 : int
  ; _pad15 : int
  }

type ('a : value mod non_float, 'phantom) t = { inner : 'a inner @@ aliased contended }
[@@unboxed]

type ('a : value mod non_float, 'phantom) queue = ('a, 'phantom) t

module Producer = struct
  type 'a t = ('a, [ `Producer ]) queue
end

module Consumer = struct
  type 'a t = ('a, [ `Consumer ]) queue

  external magic_of_producer
    :  'a Producer.t Capsule.Owned.t @ local
    -> 'a t Capsule.Owned.t @ unique
    @@ portable
    = "%identity"
end

let create ~(capacity : int) =
  if capacity <= 0
  then invalid_arg "[Bounded_spsc_queue.create]: capacity must be strictly positive";
  let producer =
    Capsule.Owned.create (fun () ->
      let contents = Array.create ~len:(Int.ceil_pow2 capacity) Null in
      { inner =
          { rd_index = 0
          ; rd_limit_cache = 0
          ; rd_contents = contents
          ; rd_capacity = capacity
          ; wr_trigger = Trigger.(source (create ()))
          ; _pad06 = 0
          ; _pad07 = 0
          ; wr_index = 0
          ; wr_limit_cache = capacity
          ; wr_contents = contents
          ; wr_capacity = capacity
          ; rd_trigger = Trigger.(source (create ()))
          ; _pad13 = 0
          ; _pad14 = 0
          ; _pad15 = 0
          }
      })
  in
  let consumer = Consumer.magic_of_producer (borrow_ producer) in
  #(producer, consumer)
;;

let%test_unit "['a t] is 15 words (16 including the header)" =
  let #(producer, _consumer) = create ~capacity:1 in
  let producer = Capsule.Owned.unwrap producer in
  [%test_eq: int] 15 (Obj.size (Obj.repr producer))
;;

(* Duplicated to make sure we only read from the reader's cache line in the reader, and
   the writer's cache line in the writer. These fields will have the same value. *)
let wr_mask t = Array.length t.inner.wr_contents - 1
let rd_mask t = Array.length t.inner.rd_contents - 1

module Pushed_or_full = struct
  type 'a t =
    | Pushed
    | Full of 'a
  [@@or_null] [@@deriving sexp_of]
end

[%%template
[@@@kind_set.define supported = ((_ : (_ : value)), (_ : (_ : value mod non_pointer)))]

let try_push_without_signal (type a : k mod non_float) (t : (a, _) t) a
  : _ Pushed_or_full.t
  =
  let current_wr_index = Atomic.Loc.get [%atomic.loc t.inner.wr_index] in
  (* SAFETY: It is safe to [Obj.magic_uncontended] to read and write
     [t.inner.wr_limit_cache] here because only the producer can touch
     [t.inner.wr_limit_cache] *)
  if current_wr_index = (Obj.magic_uncontended t.inner).wr_limit_cache
     &&
     let capacity = t.inner.wr_capacity in
     let wr_limit = Atomic.Loc.get [%atomic.loc t.inner.rd_index] + capacity in
     (Obj.magic_uncontended t.inner).wr_limit_cache <- wr_limit;
     current_wr_index = wr_limit
  then Full a
  else (
    let idx = current_wr_index land wr_mask t in
    let arr = (Obj.magic_uncontended t.inner).wr_contents in
    [%debug assert (idx < Array.length arr)];
    Array.unsafe_set arr idx (This { portended = a });
    Atomic.Loc.set [%atomic.loc t.inner.wr_index] (current_wr_index + 1);
    Pushed)
[@@kind k = supported]
;;

type ('a, 'r) res =
  | Terminated : ('a, 'a) res
  | Or_canceled : ('a, 'a Or_canceled.t) res

let[@inline] push_success (type r) t (res : (unit, r) res) : r =
  (* Upon successfully pushing to the queue, signal a sleeping consumer (if one exists). *)
  Trigger.Source.signal (Atomic.Loc.get [%atomic.loc t.inner.rd_trigger]);
  match res with
  | Or_canceled -> Completed ()
  | Terminated -> ()
[@@kind _ = supported]
;;

let[@inline] try_push t a : _ Pushed_or_full.t =
  let a =
    (* SAFETY: The API ensures that the value is restricted to [once] when it is read out
       of the queue. *)
    (Obj.magic_many [@mode portable contended unique]) a
  in
  match (try_push_without_signal [@kind k]) t a with
  | Pushed ->
    (push_success [@kind k]) t Terminated;
    Pushed
  | Full a -> Full a
[@@kind k = supported]
;;

let[@inline never] rec push_slow_path
  : type (a : k mod non_float) r.
    Await.t @ local
    -> Cancellation.t @ local
    -> (a, _) t @ local
    -> a @ contended once portable unique
    -> (unit, r) res
    -> r
  =
  fun w cancellation t a res ->
  let a =
    (* SAFETY: The API ensures that the value is restricted to [once] when it is read out
       of the queue *)
    (Obj.magic_many [@mode portable contended unique]) a
  in
  (* Pushing failed; go to sleep until the consumer calls [pop] *)
  let trigger = Trigger.create () in
  Atomic.Loc.set [%atomic.loc t.inner.wr_trigger] (Trigger.source trigger);
  (* Once the trigger was installed, try to push again (in case a consumer raced us) *)
  match try_push_without_signal t a with
  | Pushed ->
    (* A consumer raced us going to sleep! We can just return (because [try_push]
       succeeded) *)
    push_success t res [@nontail]
  | Full a ->
    (* Now we can actually go to sleep *)
    Await.await_until_terminated_or_canceled w cancellation trigger;
    if Await.is_terminated w
    then raise Await.Terminated
    else (
      match res with
      | Or_canceled ->
        if Cancellation.Expert.is_canceled_ignore_termination cancellation
        then Canceled
        else
          (* No need for a backoff here; we just got woken up from an await *)
          (push_slow_path [@kind k]) w cancellation t a res
      | Terminated ->
        (* No need for a backoff here; we just got woken up from an await *)
        (push_slow_path [@kind k]) w cancellation t a res)
[@@kind k = supported]
;;

let[@inline] push_fast_path w cancellation t a res =
  let a =
    (* SAFETY: The API ensures that the value is restricted to [once] when it is read out
       of the queue *)
    (Obj.magic_many [@mode portable contended unique]) a
  in
  match (try_push_without_signal [@kind k]) t a with
  | Pushed -> (push_success [@kind k]) t res [@nontail]
  | Full a -> (push_slow_path [@kind k]) w cancellation t a res
[@@kind k = supported]
;;

let push w t a = (push_fast_path [@kind k]) w Cancellation.never t a Terminated
[@@kind k = supported]
;;

let push_or_cancel w c t a = (push_fast_path [@kind k]) w c t a Or_canceled
[@@kind k = supported]
;;

(* *)

let try_pop_without_signal (type a : k mod non_float) (t : (a, _) t) =
  let current_rd_index = Atomic.Loc.get [%atomic.loc t.inner.rd_index] in
  (* SAFETY: It is safe to [Obj.magic_uncontended] to read and write
     [t.inner.rd_limit_cache] here because only the consumer can touch
     [t.inner.rd_limit_cache] *)
  if (Obj.magic_uncontended t.inner).rd_limit_cache = current_rd_index
     &&
     let rd_limit = Atomic.Loc.get [%atomic.loc t.inner.wr_index] in
     (Obj.magic_uncontended t.inner).rd_limit_cache <- rd_limit;
     rd_limit = current_rd_index
  then Null
  else (
    let index = current_rd_index land rd_mask t in
    let value = (Obj.magic_uncontended t.inner.rd_contents).(index) in
    (Obj.magic_uncontended t.inner.rd_contents).(index) <- Null;
    Atomic.Loc.set [%atomic.loc t.inner.rd_index] (current_rd_index + 1);
    value)
[@@kind k = supported]
;;

let[@inline] pop_success
  (type (a : k mod non_float) r)
  t
  (value : a @ contended portable)
  (res : (a, r) res)
  : r @ contended once portable unique
  =
  (* Upon successfully popping from the queue, remove and signal a sleeping producer (if
     one exists). *)
  Trigger.Source.signal (Atomic.Loc.get [%atomic.loc t.inner.wr_trigger]);
  let value =
    (* SAFETY: Every value is pushed in the queue at unique, and only read from the queue
       once *)
    (Obj.magic_unique [@mode contended portable]) value
  in
  match res with
  | Or_canceled -> Completed value
  | Terminated -> value
[@@kind k = supported]
;;

let[@inline] try_pop
  : type (a : k mod non_float).
    a Consumer.t @ local -> a or_null @ contended once portable unique
  =
  fun t ->
  match (try_pop_without_signal [@kind k]) t with
  | This { portended = value } -> This ((pop_success [@kind k]) t value Terminated)
  | Null -> Null
[@@kind k = supported]
;;

let[@inline never] rec pop_slow_path
  : type (a : k mod non_float) r.
    _ @ local
    -> _ @ local
    -> (a, _) t @ local
    -> (a, r) res
    -> r @ contended once portable unique
  =
  fun w cancellation t res ->
  (* Popping failed; go to sleep until the producer calls [push] *)
  let trigger = Trigger.create () in
  Atomic.Loc.set [%atomic.loc t.inner.rd_trigger] (Trigger.source trigger);
  (* Once the trigger was installed, try to pop again (in case a producer raced us) *)
  match try_pop_without_signal t with
  | This { portended = value } ->
    (* A producer raced us going to sleep! We can just return the (successful) result of
       the pop. *)
    pop_success t value res [@nontail]
  | Null ->
    (* Now we can actually go to sleep *)
    Await.await_until_terminated_or_canceled w cancellation trigger;
    if Await.is_terminated w
    then raise Await.Terminated
    else (
      match res with
      | Or_canceled ->
        if Cancellation.Expert.is_canceled_ignore_termination cancellation
        then Canceled
        else
          (* No need for a backoff here; we just got woken up from an await *)
          (pop_slow_path [@kind k]) w cancellation t res
      | Terminated ->
        (* No need for a backoff here; we just got woken up from an await *)
        (pop_slow_path [@kind k]) w cancellation t res)
[@@kind k = supported]
;;

let[@inline] pop_fast_path w cancellation t res =
  match (try_pop_without_signal [@kind k]) t with
  | This { portended = value } -> (pop_success [@kind k]) t value res [@nontail]
  | Null -> (pop_slow_path [@kind k]) w cancellation t res
[@@kind k = supported]
;;

let pop w t = (pop_fast_path [@kind k]) w Cancellation.never t Terminated
[@@kind k = supported]
;;

let pop_or_cancel w c t = (pop_fast_path [@kind k]) w c t Or_canceled
[@@kind k = supported]
;;]

(* *)

let capacity t = t.inner.rd_capacity
let equal a b = phys_equal a.inner b.inner

let approximate_length t =
  let rd_index = Atomic.Loc.get [%atomic.loc t.inner.rd_index] in
  let wr_index = Atomic.Loc.get [%atomic.loc t.inner.wr_index] in
  wr_index - rd_index
;;
