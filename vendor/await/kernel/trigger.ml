open! Base
open! Portable_kernel

(* The underlying state machine of a trigger:

   {v
     [create]
        |
        v
      Initial------------------------[signal]---------------------+
        |                                                         |
        |                                                         v
        +-[on_signal|set_awaiting]-> Awaiting -[signal|drop]-> Signaled
                                        ^
                                        |
                               [create_with_action]
   v}

   The [Signaled] state is terminal. *)

type ('c, _) state =
  | Initial : ('c, [> `Initial ]) state
  | Awaiting :
      { action : 'c @ contended portable unique -> unit @@ portable
      ; context : 'c @@ portable
      }
      -> ('c, [> `Awaiting ]) state
  | Signaled : ('c, [> `Signaled ]) state

type packed = P : ('c, [< `Initial | `Awaiting | `Signaled ]) state -> packed
[@@unboxed]

type t = packed Atomic.t

let is_signalled t =
  match Atomic.get t with
  | P Signaled -> true
  | P (Awaiting _ | Initial) -> false
;;

module Source = struct
  type nonrec t = t

  let same = Base.phys_equal

  let[@inline] call (Awaiting r : (_, [ `Awaiting ]) state) =
    (* The [magic_unique] below is safe because either the [context] value was given as
       unique for [on_signal] or it is [mod aliased] if given via [Awaiting.create]. *)
    r.action ((Obj.magic_unique [@mode contended portable]) r.context)
  ;;

  let[@cold] signal_slow_path (t : t) (Awaiting _ as awaiting : (_, [ `Awaiting ]) state) =
    (* This non-inlined slow path generates two slow calls: the [compare_and_set] involves
       a C call and the [action] calls an unknown function. Keeping this non-inlined
       reduces code size and should not decrease performance significantly. *)
    match
      Atomic.compare_and_set t ~if_phys_equal_to:(P awaiting) ~replace_with:(P Signaled)
    with
    | Set_here -> call awaiting
    | Compare_failed -> ()
  ;;

  let[@inline] signal t =
    (* The inlined fast path carefully minimizes the size of generated code and makes
       [signal] as fast as possible in the fast cases. *)
    let current = Atomic.get t in
    if not (phys_equal current (P Signaled))
    then (
      match
        (* This generates an instruction as [Initial] and [Signaled] are both immediates.

           We assume here that the state is [Initial]. In case it isn't, the core will get
           exclusive ownership of the cache line and likely the second [compare_and_set]
           on the [signal_slow_path] will be faster, which means that the extra write is
           likely not as expensive as it might seem. *)
        Atomic.compare_exchange t ~if_phys_equal_to:(P Initial) ~replace_with:(P Signaled)
      with
      | P (Signaled | Initial) -> ()
      | P (Awaiting _ as awaiting) -> signal_slow_path t awaiting)
  ;;

  let is_signalled = is_signalled

  module For_testing = struct
    let signal_if_awaiting t =
      match Atomic.get t with
      | P (Signaled | Initial) -> ()
      | P (Awaiting _ as awaiting) ->
        (match
           Atomic.compare_and_set
             t
             ~if_phys_equal_to:(P awaiting)
             ~replace_with:(P Signaled)
         with
         | Set_here -> call awaiting
         | Compare_failed -> ())
    ;;
  end
end

module Awaiting = struct
  type 'c t = (('c, [ `Awaiting ]) state Modes.t[@modality aliased contended many])

  let create (type c : value mod aliased contended many portable) ~f:action (context : c)
    : c t
    =
    { modal = Awaiting { action; context } }
  ;;
end

module Set_or_already_signalled = struct
  type 'c t =
    | Already_signalled
    | Set of 'c
  [@@or_null] [@@deriving sexp_of ~stackify, equal ~localize]
end

let[@zero_alloc] set_awaiting t ({ modal = Awaiting r as awaiting } : _ Awaiting.t) =
  (* We do not bother getting the state first as this should be called only once, we don't
     e.g. need to allocate here, and typically we expect that the caller has already
     checked whether the trigger was signalled to avoid the (potential) allocation of the
     awaiting state value. *)
  match
    Atomic.compare_exchange t ~if_phys_equal_to:(P Initial) ~replace_with:(P awaiting)
  with
  | P Initial -> Set_or_already_signalled.Set r.context
  | P Signaled -> Already_signalled
  | P (Awaiting _) -> failwith "Trigger.set_awaiting: already awaiting"
;;

let on_signal t ~f:action context =
  let action = (Obj.magic_many [@mode portable]) action in
  let context = (Obj.magic_many [@mode contended portable]) context in
  let[@cold] already_awaiting () = failwith "Trigger.on_signal: already awaiting" in
  match Atomic.get t with
  | P Signaled -> This ((Obj.magic_unique [@mode contended portable]) context)
  | P (Awaiting _) -> already_awaiting ()
  | P Initial ->
    let awaiting = Awaiting { action; context } in
    (match
       Atomic.compare_exchange t ~if_phys_equal_to:(P Initial) ~replace_with:(P awaiting)
     with
     | P Initial -> Null
     | P Signaled -> This ((Obj.magic_unique [@mode contended portable]) context)
     | P (Awaiting _) -> already_awaiting ())
;;

module Dropped_or_already_signalled = struct
  type t =
    | Already_signalled
    | Dropped
  [@@deriving sexp_of ~stackify, equal ~localize]
end

let drop t : Dropped_or_already_signalled.t =
  match Atomic.get t with
  | P Signaled -> Already_signalled
  | P Initial -> failwith "Trigger.drop: not awaiting"
  | P (Awaiting _) as if_phys_equal_to ->
    (match Atomic.compare_and_set t ~if_phys_equal_to ~replace_with:(P Signaled) with
     | Set_here -> Dropped
     | Compare_failed -> Already_signalled)
;;

let%template source t = t [@@mode m = (global, local)]
let create () = Atomic.make (P Initial)

let create_with_action ~f:action context =
  let context = (Obj.magic_many [@mode contended portable]) context in
  Atomic.make
    (P (Awaiting { action = (Obj.magic_many [@mode portable]) action; context }))
;;
