open Core

(** A dictionary is a map representing the serialization of a value. An entry of the map
    can potentially be converted into a subdictionary representing a subvalue, typically a
    constructed variant or record field. *)

module type Key = sig @@ portable
  type t [@@deriving sexp_of]

  include Comparable.S_plain with type t := t

  val create : Key.t -> key_kind:Key_kind.t -> t

  (** [matches (create key ~key_kind:_) key] should be [true].
      [matches (create key ~key_kind:_) key'] should be [false] if [key] and [key'] have a
      different [name] and/or [id], depending on the implementation. *)
  val matches : t -> Key.t -> bool
end

module For_serializer = struct
  module type Value = sig @@ portable
    type t

    val serialize : (module All_formats.S with type t = 'a) -> 'a -> t
  end

  module type Basic = sig @@ portable
    module Key : Key
    module Value : Value

    val nested_map_to_value
      :  ( Key.t
           , (Key.t, Value.t, Key.comparator_witness) Nested_map.t
           , Key.comparator_witness )
           Map.t
      -> Value.t
  end

  (*_ It's important that [S] starts with [@@ portable], see the comment on the
      implementation of [serializer_portably]. *)
  module type S = sig @@ portable
    module Key : Key
    module Value : Value

    type t

    val empty : t
    val singleton : Key.t -> t -> t

    (** [merge_recursively_exn] is essentially a [Map.merge], except in the [`Both] case,
        it recursively calls [merge_recursively_exn].

        For example (using sexp dictionaries and assuming an [of_string] and [to_string]
        function are in scope for sexp dictionaries):

        {[
          Sexp_dictionary.merge_recursively_exn
            [ of_string "((a ((b ((c ()))))))"; of_string "((a ((b ((d ())))))(e ()))" ]
          |> to_string
        ]}

        returns ["((a ((b ((c ()) (d ())))))(e ()))"] and

        {[
          Sexp_dictionary.merge_recursively_exn
            [ of_string "((a ((b ((c ()))))))"; of_string "((a ((b 17))))" ]
          |> to_string
        ]}

        raises an exception. *)
    val merge_recursively_exn : t list -> t

    val of_value : Value.t -> t
    val to_value : t -> Value.t
  end
end

module For_deserializer = struct
  module type Value = sig
    type t

    val deserialize : (module All_formats.S with type t = 'a) -> t -> 'a
  end

  module type Basic = sig @@ portable
    module Key : Key
    module Value : Value

    (** There's something a bit subtle going on with this function. When [Dictionary]
        calls this function, it's telling the module [M] implementing [Basic] that the
        passed [Value.t] can be interpreted as a map and asks [M] to find the map.
        However, [M] is allowed to choose whether to eagerly convert the value to a nested
        map to the fullest possible level of nesting or not.

        The two existing cases of binio and sexp representations want to make different
        choices here: The binio representation will immediately convert the value to a map
        with the fullest depth for efficiency: (this is because every pass through
        [Binable.to_string] is going to do its own allocation, so it's better to just do
        it once).

        On the other hand, the sexp representation will just do one level of unwrapping
        because, unlike the binio representation, it's not necessary for efficiency and in
        the sexp representation you can't actually tell what the full level of nesting
        should be! (That is, you can't tell what it should be without changing the sexp
        format that would make it unacceptably different from the sexp format that humans
        are now used to.) *)
    val nested_map_of_value_exn
      :  Value.t
      -> ( Key.t
           , (Key.t, Value.t, Key.comparator_witness) Nested_map.t
           , Key.comparator_witness )
           Map.t
  end

  (*_ It's important that [S] starts with [@@ portable], see the comment on the
      implementation of [deserializer_portably]. *)
  module type S = sig @@ portable
    module Key : Key
    module Value : Value

    type t

    val find : t -> Key.t -> t Or_error.t
    val of_value : Value.t -> t
    val to_value_exn : t -> Value.t
    val all_paths : t -> Key.t list list
  end
end

module type S = sig @@ portable
  type value

  (* As a stopgap before the mode system supports properly modal modules, we expose the
     (magic) ability to get one's hands on portable/uncontended versions of the modules.
  *)

  val get_for_serializer : unit -> (module For_serializer.S with type Value.t = value)
  val get_for_deserializer : unit -> (module For_deserializer.S with type Value.t = value)

  module For_serializer : For_serializer.S with type Value.t = value
  module For_deserializer : For_deserializer.S with type Value.t = value
end

module type Dictionary = sig @@ portable
  module type Key = Key
  module type S = S

  module For_serializer = For_serializer
  module For_deserializer = For_deserializer

  module Make_for_serializer (Basic : For_serializer.Basic) :
    For_serializer.S with module Value = Basic.Value

  module Make_for_deserializer (Basic : For_deserializer.Basic) :
    For_deserializer.S with module Value = Basic.Value
end
