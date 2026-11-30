@@ portable

open Core

(** A ['a t] is a way of converting a ['a] to a sexp or bin-io string, together with
    information about which fields will be written (and in what formats) when it does so. *)
type 'a t = ('a, Conversion.serializer) Conversion.t

include Conversion.S with type 'a t := 'a t

val%template lift : 'a t @ p -> f:('b -> 'a) @ p -> 'b t @ p
[@@mode p = (portable, nonportable)]

(** [will_not_serialize_if_path_unknown t] behaves exactly like [t] at runtime, but
    represents a promise by the user that this serializer will not be called if the
    deserializer doesn't know the current path.

    For example, in this code:

    {[
      module Baz_args = struct
        type t = int [@@deriving trace_types]

        let serializer =
          Trace_types.Serializer.will_not_serialize_if_path_unknown serializer
        ;;
      end

      type t =
        | Foo
        | Bar
        | Baz of Baz_args.t
      [@@deriving trace_types]
    ]}

    the derived [serializer] for [t] will actually serialize any of the the three
    constructors at runtime, but the user has promised that they won't attempt to
    serialize [Baz] if it'll be read by any deserializer that doesn't know the Baz path,
    and this promise is taken into account by the static trace-types check.

    It's not expected that end-users will directly use this function. Instead this
    function is wrapped up in [Deserialize_only], which creates a scenario where this
    promise is very easy to keep. *)
val%template will_not_serialize_if_path_unknown : 'a t @ p -> 'a t @ p
[@@mode p = (portable, nonportable)]

(** Serialize a single value in multiple ways.

    [Trace_types_node_check] will ensure that "enough" of these values are actually read
    by the deserializer. (This is to prevent you from adding something like a
    [mode : Prod_or_dev.t] field and having a deserializer blithely ignore it.)

    For [deserialization_requirement = All_must_be_deserialized], trace types will ensure
    that every serialized value in the list is deserialized. This is useful for records.

    For [deserialization_requirement = At_least_one_must_be_deserialized], trace types
    will ensure that at least one value is serialized. This is useful for something like a
    "version bridge", where you're serializing multiple different versions of a value. In
    that situation, you don't expect a deserializer to read all of them (that would defeat
    the purpose of the version bridge), but you do expect each deserializer to read at
    least one.

    For [deserialization_requirement = No_requirement], nothing is checked. This is useful
    for something like a new record field where you just want some kind of "best effort"
    semantics. This behavior is also wrapped up in the [Deserialization_not_required.t]
    type.

    [deserialization_requirement] defaults to [At_least_one_must_be_deserialized] and
    [deserialization_requirement_for_current_deserializers] defaults to
    [`Only_first_serializer_must_be_deserialized]. See [Deserialization_requirements] for
    the distinction between the two. *)
val%template all
  :  ?deserialization_requirement:Deserialization_requirement.t
  -> ?deserialization_requirement_for_current_deserializers:
       [ `Only_first_serializer_must_be_deserialized
       | `Other of Deserialization_requirement.t
       ]
  -> 'a t list @ p
  -> 'a t @ p
[@@mode p = (portable, nonportable)]

(** Remove the deserialization requirement (i.e., set it to [No_requirement]) recursively;
    that is, descending into stable constructors. Useful for types that are supposed to be
    fully forward- and backward-compatible. *)
val%template recursively_remove_deserialization_requirement : 'a t @ p -> 'a t @ p
[@@mode p = (portable, nonportable)]

(** This is intended for use inside this library, although there's no harm in using it
    outside the library. *)
module Untyped : sig
  type t =
    | Both of t * t
    | Either of t * t
    | With_loc_for_one_sided of t * Source_code_position.t
    | Move_down of t * Key.t
    | Move_up
    | All of t list * Deserialization_requirements.t
    | Nothing
    | Unit
    | Atom of t list * Type_constructor_digest.t
    | Lift of t
    | Will_not_serialize_if_path_unknown of t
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
      type t [@@deriving bin_io, compare ~localize, sexp]

      val of_v2 : V2.t -> t
      val to_v2_exn : t -> V2.t
    end

    module V4 : sig
      type t [@@deriving bin_io, compare ~localize, sexp]

      val of_v3 : V3.t -> t
      val to_v3 : t -> V3.t
    end

    module V5 : sig
      type nonrec t = t [@@deriving bin_io, compare ~localize, sexp]

      val of_v4 : V4.t -> t
      val to_v4_exn : t -> V4.t
    end
  end
end

val untyped : _ t -> Untyped.t

module Private : sig
  val run
    :  (module Dictionary.For_serializer.S with type Value.t = 'repr)
    -> 'a t
    -> 'a
    -> 'repr
end
