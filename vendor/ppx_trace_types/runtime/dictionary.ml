open Core
include Dictionary_intf

module Make_for_serializer (Basic : sig
  @@ portable
    include For_serializer.Basic
  end) =
struct
  module Key = Basic.Key
  module Value = Basic.Value

  type t = (Key.t, Value.t, Key.comparator_witness) Nested_map.t

  let empty : t = Map Key.Map.empty
  let singleton key t : t = Map (Key.Map.singleton key t)
  let of_value x : t = Value x

  let to_value (t : t) =
    match t with
    | Value x -> x
    | Map map -> Basic.nested_map_to_value map
  ;;

  let rec merge_recursively_exn (t's : t list) =
    match t's with
    | [ t ] -> t
    | l ->
      let map =
        List.concat_map l ~f:(function
          | Map map -> Map.to_alist map
          | Value _ -> failwith "attempt to merge values")
        |> Map.of_alist_multi (module Key)
        |> Map.map ~f:(function
          | [ t ] -> t
          | t's -> merge_recursively_exn t's)
      in
      Map map
  ;;
end

module Make_for_deserializer (Basic : For_deserializer.Basic) = struct
  module Key = Basic.Key
  module Value = Basic.Value

  (* [!t] only ever changes from [Value] to [Map], and that's done by [make_map] below. *)
  type t' =
    | Value of Value.t
    | Map of (Key.t, t, Key.comparator_witness) Map.t

  and t = t' ref

  let rec of_nested_map (nested_map : _ Nested_map.t) =
    match nested_map with
    | Value x -> ref (Value x)
    | Map map -> ref (Map (Map.map map ~f:of_nested_map))
  ;;

  (* [make_map] ensures that [!t] is [Map map] and returns that [map]. *)
  let make_map t =
    match !t with
    | Map map -> map
    | Value v ->
      let map = Map.map (Basic.nested_map_of_value_exn v) ~f:of_nested_map in
      t := Map map;
      map
  ;;

  let find t key = Map.find_or_error (make_map t) key
  let of_value v = ref (Value v)

  let to_value_exn t =
    match !t with
    | Value v -> v
    | Map _ -> failwith "not a value"
  ;;

  let rec all_paths t =
    match !t with
    | Value _ -> [ [] ]
    | Map map ->
      List.concat_map (Map.to_alist map) ~f:(fun (key, t) ->
        [] :: List.map (all_paths t) ~f:(fun path -> key :: path))
  ;;
end
