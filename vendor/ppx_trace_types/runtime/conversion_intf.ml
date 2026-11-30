open Core

(** The common subset of the Serializer and Deserializer APIs.

    To a first approximation, the interfaces for constructing serializers/deserializers
    are interfaces for constructing type expressions. That approximation is what is
    captured here.

    For example, this record type:
    {[
      type t =
        { foo : int
        ; bar : char
        }
    ]}

    can be represented as
    {[
      both
        (nested_directly ~name:"foo" ~id:0 (stable (module Int)))
        (nested_directly ~name:"bar" ~id:1 (stable (module Char)))
    ]}

    Similarly, this variant type:
    {[
      type t =
        | Foo of int
        | Bar of char
    ]}

    can be represented as
    {[
      either
        (nested_directly ~name:"foo" ~id:0 (stable (module Int)))
        (nested_directly ~name:"bar" ~id:1 (stable (module Char)))
    ]}

    Note that we just changed the [both] to an [either] in the second representation.

    The [Serializer] and [Deserializer] interfaces provide [map] and [lift] functions
    respectively that can be used to the nested pair and [Either] types built up this way
    into record and variant types. *)
module type S = sig @@ portable
  type 'a t : value mod contended

  (** building up serializers/deserializers as type expressions *)

  val%template stable
    :  here:[%call_pos]
    -> ((module One_format.S with type t = 'a)[@mode p])
    -> 'a t @ p
  [@@mode p = (portable, nonportable)]

  (** Currently, the [key_kind] is used by the sexp serializer and nothing else.
      Specifying it correctly helps give better-looking sexps, but specifying it
      incorrectly doesn't break anything in terms of parseability. *)
  val%template move_down : ?key_kind:Key_kind.t -> 'a t @ p -> key:Key.t -> 'a t @ p
  [@@mode p = (portable, nonportable)]

  (** [move_up] is dual to [move_down]: while [move_down] takes a [key] and [t] and
      "operates" [t] as if it were at field "key", [move_up] takes an [f], passes it the
      "key" that it's underneath, and "operates" the returned [t] as if it's one level up.

      If [move_up] is not below any [move_down], then it will essentially be ignored
      (where the meaning of "ignored" differs between the [Serializer] and [Deserializer]
      case). *)
  val%template move_up : (Key.t -> key_kind:Key_kind.t -> 'a t @ p) @ p -> 'a t @ p
  [@@mode p = (portable, nonportable)]

  (** [(!^) t] is [move_up (Fn.const t)]. *)
  val%template ( !^ ) : 'a t @ p -> 'a t @ p
  [@@mode p = (portable, nonportable)]

  (** Allows a ['a t] to "pass through" an arbitrary type constructor [M.t].

      Functors [Stable_with_<n>_parameters] for arbitrary [n] can be added here as needed. *)
  module%template Stable_with_one_parameter (M : One_format.S1 [@mode p]) : sig
    val%template make : here:[%call_pos] -> 'a t @ p' -> 'a M.t t @ p' @@ p
    [@@mode p' = (p, nonportable)]
  end
  [@@mode p = (portable, nonportable)]

  module%template Stable_with_two_parameters (M : One_format.S2 [@mode p]) : sig
    val make : here:[%call_pos] -> 'a t @ p' -> 'b t @ p' -> ('a, 'b) M.t t @ p' @@ p
    [@@mode p' = (p, nonportable)]
  end
  [@@mode p = (portable, nonportable)]

  module%template Stable_with_three_parameters (M : One_format.S3 [@mode p]) : sig
    val make
      :  here:[%call_pos]
      -> 'a t @ p'
      -> 'b t @ p'
      -> 'c t @ p'
      -> ('a, 'b, 'c) M.t t @ p'
      @@ p
    [@@mode p' = (p, nonportable)]
  end
  [@@mode p = (portable, nonportable)]

  val%template both : 'a t @ p -> 'b t @ p -> ('a * 'b) t @ p
  [@@mode p = (portable, nonportable)]

  (** Note that, although [either] has the same type for both [Serializer] and
      [Deserializer], the order of the arguments matters for [Deserializer] and not
      [Serializer].

      That is [Deserializer.either t1 t2] will try [t1] first and if that fails try [t2],
      while [Serializer.either t1 t2] just chooses which of [t1] or [t2] to use as the
      writer depending on its input. *)
  val%template either : 'a t @ p -> 'b t @ p -> ('a, 'b) Either.t t @ p
  [@@mode p = (portable, nonportable)]

  val unit : unit t
  val nothing : Nothing.t t

  (** [with_loc_for_one_sided t [%here]] tags [t] with a source code position such that
      the node check will ensure that no executable has both a serializer and deserializer
      for any given location. This is used by the modules in [One_sided] to ensure that a
      runtime exceptions aren't raised. *)
  val%template with_loc_for_one_sided : 'a t @ p -> Source_code_position.t -> 'a t @ p
  [@@mode p = (portable, nonportable)]
end

type serializer = Serializer
type deserializer = Deserializer

module Any_or_all_arg = struct
  type 'which t : value mod contended portable =
    | Unit : deserializer t
    | Deserialization_requirements : Deserialization_requirements.t -> serializer t
end

module type Conversion = sig @@ portable
  module type S = S

  type nonrec serializer = serializer
  type nonrec deserializer = deserializer

  module Any_or_all_arg = Any_or_all_arg
  module Or_portable : T1

  (** A "mode-polymorphic" function. You can only extract [if_portable] if you have the
      [t] at portable. *)
  module With_portable : sig
    type ('if_nonportable
         , 'if_portable)
         t :
         value mod contended with 'if_nonportable with 'if_portable

    val get : ('a, _) t -> 'a

    val%template get : (_, 'a) t @ portable -> 'a @ portable [@@mode portable]
  end

  type ('a, 'which) t : value mod contended = private
    | Both : ('a, 'which) t * ('b, 'which) t -> ('a * 'b, 'which) t
    | Either : ('a, 'which) t * ('b, 'which) t -> (('a, 'b) Either.t, 'which) t
    | Move_down of ('a, 'which) t * Key.t * Key_kind.t
    | Move_up of (Key.t -> key_kind:Key_kind.t -> ('a, 'which) t Or_portable.t)
    | Any_or_all : ('a, 'which) t list * 'which Any_or_all_arg.t -> ('a, 'which) t
    | Nothing : (Nothing.t, _) t
    | Unit : (unit, _) t
    | With_loc_for_one_sided of ('a, 'which) t * Source_code_position.t
    | Stable of 'a One_format.t * Source_code_position.t
    | Stable1 :
        ('a, 'which) t
        * ( 'a All_formats.t -> 'b All_formats.t
            , 'a All_formats.t @ portable -> 'b All_formats.t @ portable )
            With_portable.t
        * Type_constructor_digest.t
        -> ('b, 'which) t
    | Stable2 :
        ('a, 'which) t
        * ('b, 'which) t
        * ( 'a All_formats.t -> 'b All_formats.t -> 'c All_formats.t
            , 'a All_formats.t @ portable
              -> 'b All_formats.t @ portable
              -> 'c All_formats.t @ portable )
            With_portable.t
        * Type_constructor_digest.t
        -> ('c, 'which) t
    | Stable3 :
        ('a, 'which) t
        * ('b, 'which) t
        * ('c, 'which) t
        * ( 'a All_formats.t -> 'b All_formats.t -> 'c All_formats.t -> 'd All_formats.t
            , 'a All_formats.t @ portable
              -> 'b All_formats.t @ portable
              -> 'c All_formats.t @ portable
              -> 'd All_formats.t @ portable )
            With_portable.t
        * Type_constructor_digest.t
        -> ('d, 'which) t
    | Lift : ('a, serializer) t * ('b -> 'a) -> ('b, serializer) t
    | Will_not_serialize_if_path_unknown : ('a, serializer) t -> ('a, serializer) t
    | Return : (unit -> 'a) -> ('a, deserializer) t
    | Return_immutable : ('a : value mod contended). 'a -> ('a, deserializer) t
    | Map : ('a, deserializer) t * ('a -> 'b) -> ('b, deserializer) t
    | Disallow_unused_fields : ('a, deserializer) t -> ('a, deserializer) t

  val unit : (unit, _) t
  val nothing : (Nothing.t, _) t

  val%template stable
    :  here:[%call_pos]
    -> ((module One_format.S with type t = 'a)[@mode p])
    -> ('a, _) t @ p
  [@@mode p = (portable, nonportable)]

  val return : 'a -> ('a, deserializer) t

  val%template return_immutable
    : ('a : value mod contended).
    'a @ p -> ('a, deserializer) t @ p
  [@@mode p = (portable, nonportable)]

  val%template return_thunk : (unit -> 'a) @ p -> ('a, deserializer) t @ p
  [@@mode p = (portable, nonportable)]

  val%template move_down
    :  ?key_kind:Key_kind.t
    -> ('a, 'which) t @ p
    -> key:Key.t
    -> ('a, 'which) t @ p
  [@@mode p = (portable, nonportable)]

  val%template move_up
    :  (Key.t -> key_kind:Key_kind.t -> ('a, 'which) t @ p) @ p
    -> ('a, 'which) t @ p
  [@@mode p = (portable, nonportable)]

  val%template ( !^ ) : ('a, 'which) t @ p -> ('a, 'which) t @ p
  [@@mode p = (portable, nonportable)]

  val%template both : ('a, 'which) t @ p -> ('b, 'which) t @ p -> ('a * 'b, 'which) t @ p
  [@@mode p = (portable, nonportable)]

  val%template either
    :  ('a, 'which) t @ p
    -> ('b, 'which) t @ p
    -> (('a, 'b) Either.t, 'which) t @ p
  [@@mode p = (portable, nonportable)]

  val%template disallow_unused_fields
    :  ?recurse_into_stable_constructors:bool
    -> ('a, deserializer) t @ p
    -> ('a, deserializer) t @ p
  [@@mode p = (portable, nonportable)]

  val%template recursively_remove_deserialization_requirement
    :  ('a, serializer) t @ p
    -> ('a, serializer) t @ p
  [@@mode p = (portable, nonportable)]

  val%template map
    :  ('a, deserializer) t @ p
    -> f:('a -> 'b) @ p
    -> ('b, deserializer) t @ p
  [@@mode p = (portable, nonportable)]

  val%template lift : ('a, serializer) t @ p -> f:('b -> 'a) @ p -> ('b, serializer) t @ p
  [@@mode p = (portable, nonportable)]

  val%template will_not_serialize_if_path_unknown
    :  ('a, serializer) t @ p
    -> ('a, serializer) t @ p
  [@@mode p = (portable, nonportable)]

  val%template any_or_all
    :  ('a, 'which) t list @ p
    -> 'which Any_or_all_arg.t
    -> ('a, 'which) t @ p
  [@@mode p = (portable, nonportable)]

  val%template with_loc_for_one_sided
    :  ('a, 'which) t @ p
    -> Source_code_position.t
    -> ('a, 'which) t @ p
  [@@mode p = (portable, nonportable)]

  module%template Stable_with_one_parameter (M : One_format.S1 [@mode p]) : sig
    val%template make
      :  here:[%call_pos]
      -> ('a, 'which) t @ p'
      -> ('a M.t, 'which) t @ p'
      @@ p
    [@@mode p' = (p, nonportable)]
  end
  [@@mode p = (portable, nonportable)]

  module%template Stable_with_two_parameters (M : One_format.S2 [@mode p]) : sig
    val%template make
      :  here:[%call_pos]
      -> ('a, 'which) t @ p'
      -> ('b, 'which) t @ p'
      -> (('a, 'b) M.t, 'which) t @ p'
      @@ p
    [@@mode p' = (p, nonportable)]
  end
  [@@mode p = (portable, nonportable)]

  module%template Stable_with_three_parameters (M : One_format.S3 [@mode p]) : sig
    val%template make
      :  here:[%call_pos]
      -> ('a, 'which) t @ p'
      -> ('b, 'which) t @ p'
      -> ('c, 'which) t @ p'
      -> (('a, 'b, 'c) M.t, 'which) t @ p'
      @@ p
    [@@mode p' = (p, nonportable)]
  end
  [@@mode p = (portable, nonportable)]
end
