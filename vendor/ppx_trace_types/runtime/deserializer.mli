@@ portable

open Core

(** A ['a t] is a way of converting a sexp to a ['a], together with information about
    which fields it must deserialize (and in what formats) to do so. *)
type 'a t = ('a, Conversion.deserializer) Conversion.t

include Conversion.S with type 'a t := 'a t

(** A deserializer that always returns the same value.

    Use [return_thunk] to construct mutable values, as the value passed to [return] will
    be shared by all users of the deserializer.

    Use [return_immutable] as when your value belongs to a type that is provably
    immutable. *)
val return : 'a -> 'a t

(** A deserializer that runs the provided function to produce a value. *)
val%template return_thunk : (unit -> 'a) @ p -> 'a t @ p
[@@mode p = (portable, nonportable)]

(** [return_immutable] is similar to [return], but for returning values of known-immutable
    types. It is a small, but usually inconsequential, optimization to use
    [return_immutable] rather than [return] because the value is stored directly inline
    rather than being stored in a closure. *)
val%template return_immutable : ('a : value mod contended). 'a @ p -> 'a t @ p
[@@mode p = (portable, nonportable)]

val%template map : 'a t @ p -> f:('a -> 'b) @ p -> 'b t @ p
[@@mode p = (portable, nonportable)]

(** Support multiple ways that a single value may have been serialized. *)
val%template any : 'a t list @ p -> 'a t @ p
[@@mode p = (portable, nonportable)]

(** [disallow_unused_fields] controls whether or not the deserializer will raise if there
    are any fields in the sexp that it didn't look at. The trace types static checks take
    this value into account appropriately.

    It's intended for use in the case of manually-written config files. The trade-off is:

    If you wrap the generated deserializer in [disallow_unused_fields], you protect
    against misspellings. This is often useful when humans edit a file directly.

    On the other hand, if you don't wrap the generated deserializer in
    [disallow_unused_fields], you'll have more flexibility. For example, if you have two
    servers reading one manually written config file, you'll be able to add some feature
    to one server and configure it with fields that the other will ignore. If you use
    [disallow_unused_fields], you'd instead have to wait until both servers are rolled
    before configuring the new fields.

    Note that if the deserializer will never parse a sexp that's manually written, I don't
    think there's a reason to use [disallow_unused_fields].

    [recurse_into_stable_constructors] defaults to true. It's probably best explained by
    example. If you have a type like:

    {[
      type t =
        { foos : Foo.t list
        ; bar : Bar.t
        }
    ]}

    then [recurse_into_stable_constructors] determines whether or not unused fields inside
    [Foo.t] should be allowed. *)
val%template disallow_unused_fields
  :  ?recurse_into_stable_constructors:bool
  -> 'a t @ p
  -> 'a t @ p
[@@mode p = (portable, nonportable)]

(** [with_old t ~old] is a convenience function that runs both [t] and [old] but returns
    only the result of [t]. One use case is with external endpoints where you've removed
    an old field. Here you likely want a deserializer to still read the old field (e.g.,
    to raise on now-unsupported values) but to have no effect on the current type. *)
val with_old : 'a t -> old:unit t -> 'a t

(** This is intended for use inside this library, although there's no harm in using it
    outside the library. *)
module Untyped : sig
  type t =
    | Both of t * t
    | Either of t * t
    | With_loc_for_one_sided of t * Source_code_position.t
    | Move_down of t * Key.t
    | Move_up
    | Any of t list
    | Nothing
    | Unit_dictionary
    | Atom of t list * Type_constructor_digest.t
    | Return
    | Map of t
    | Disallow_unused_fields of t
  [@@deriving compare ~localize, sexp_of]

  module Stable : sig
    module V1 : sig
      type t [@@deriving bin_io, compare ~localize, sexp]
    end

    module V2 : sig
      type t [@@deriving bin_io, compare ~localize, sexp]

      val of_v1 : V1.t -> t
      val to_v1_exn : t -> V1.t
    end

    module V3 : sig
      type nonrec t = t [@@deriving bin_io, compare ~localize, sexp]

      val of_v2 : V2.t -> t
      val to_v2_exn : t -> V2.t
    end
  end
end

val untyped : _ t -> Untyped.t

module Private : sig
  val run
    :  (module Dictionary.For_deserializer.S with type Value.t = 'repr)
    -> 'a t
    -> 'repr
    -> 'a Or_error.t
end
