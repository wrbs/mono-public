open Core

type value = string

module T = struct
  module Key = struct
    include Int

    let create { Key.name = _; id } ~key_kind:_ = id
    let matches t { Key.name = _; id } = Int.( = ) t id
  end

  module Value = struct
    type t = value

    let serialize (type a) (module M : All_formats.S with type t = a) a =
      Binable.to_string (module M) a
    ;;

    let deserialize (type a) (module M : All_formats.S with type t = a) t =
      Binable.of_string (module M) t
    ;;
  end

  module T = struct
    type t =
      | Value of string
      | Map of t Int.Map.t
    [@@deriving bin_io]

    let rec to_nested_map t : _ Nested_map.t =
      match t with
      | Value s -> Value s
      | Map map -> Map (Map.map map ~f:to_nested_map)
    ;;

    let rec of_nested_map (nested_map : _ Nested_map.t) =
      match nested_map with
      | Value s -> Value s
      | Map map -> Map (Map.map map ~f:of_nested_map)
    ;;
  end

  let nested_map_to_value map = Binable.to_string (module T) (T.of_nested_map (Map map))

  let nested_map_of_value_exn s =
    match T.to_nested_map (Binable.of_string (module T) s) with
    | Value _ -> failwith "[nested_map_of_value_exn] didn't return a map"
    | Map map -> map
  ;;
end

module For_serializer = Dictionary.Make_for_serializer (T)
module For_deserializer = Dictionary.Make_for_deserializer (T)

let get_for_serializer () =
  (* We are asserting that all the val bindings of the module cross contention (i.e. do
     not contain mutable data fields). This is hard to verify automatically, but happens
     to be true here. Eventually the compiler will support checking this natively.
  *)
  Portability_hacks.magic_uncontended__promise_deeply_immutable_module
    (module For_serializer : Dictionary.For_serializer.S with type Value.t = value)
;;

let get_for_deserializer () =
  (* See comment on [get_for_serializer]. *)
  Portability_hacks.magic_uncontended__promise_deeply_immutable_module
    (module For_deserializer : Dictionary.For_deserializer.S with type Value.t = value)
;;
