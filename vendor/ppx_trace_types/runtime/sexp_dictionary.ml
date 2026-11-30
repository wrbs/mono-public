open Core

type value = Sexp.t

module Value = struct
  type t = value

  let serialize (type a) (module M : All_formats.S with type t = a) a = M.sexp_of_t a
  let deserialize (type a) (module M : All_formats.S with type t = a) t = M.t_of_sexp t
end

module Basic_for_serializer = struct
  module Key = struct
    module T = struct
      type t =
        { name : string
        ; key_kind : Key_kind.t
        }
      [@@deriving fields ~getters]

      let sexp_of_t { name; key_kind = _ } = [%sexp_of: string] name
      let compare a b = Comparable.lift ([%compare: string] [@mode local]) ~f:name a b
      let matches t { Key.name; id = _ } = String.( = ) t.name name
    end

    include T
    include Comparable.Make_plain [@mode portable] (T)

    let create { Key.name; id = _ } ~key_kind = { name; key_kind }
  end

  module Value = Value

  (* All types are stored as maps. However, to make variants look nicer, we'll strip off
     the outer pair of parentheses if it's a singleton map where the key is capitalized.

     (Note that variant types aren't always serialized as singleton maps though: there may
     be a user-specified serializer that adds other values to allow other deserializers to
     work on it.) *)
  let rec map_to_value (nested_map : _ Nested_map.t) =
    match nested_map with
    | Map map -> nested_map_to_value map
    | Value v -> v

  and nested_map_to_value map =
    let inline_record_sexp name (arg_sexp : Sexp.t) =
      match arg_sexp with
      | Atom _ -> Sexp.List [ Atom name; arg_sexp ]
      | List l -> Sexp.List (Atom name :: l)
    in
    let default_parsing () =
      let alist =
        Map.to_alist map
        |> List.sort ~compare:(fun a b ->
          Comparable.lift
            ~f:fst
            (fun a_1 b_1 ->
              Comparable.lexicographic
                [ (fun a b ->
                    Comparable.lift
                      ([%compare: float] [@mode local])
                      ~f:(fun t -> t.Key.key_kind.sort_key)
                      a
                      b)
                ; (fun a b ->
                    Comparable.lift ([%compare: string] [@mode local]) ~f:Key.name a b)
                ]
                a_1
                b_1)
            a
            b)
      in
      Sexp.List
        (List.map alist ~f:(fun ((key : Key.t), map) ->
           let sexp = map_to_value map in
           match key.key_kind.kind with
           | Variant { argument_is_inline_record = true } ->
             inline_record_sexp key.name sexp
           | Variant { argument_is_inline_record = false } | Not_a_variant ->
             Sexp.List [ Atom key.name; sexp ]))
    in
    if Map.length map <> 1
    then default_parsing ()
    else (
      match Map.to_alist map with
      | [ ({ Key.name; key_kind }, nested_map) ] ->
        (match key_kind.kind with
         | Not_a_variant -> default_parsing ()
         | Variant { argument_is_inline_record } ->
           (match nested_map with
            | Map map when Map.is_empty map && not argument_is_inline_record ->
              (* nullary constructor *)
              [%sexp_of: string] name
            | _ ->
              (* non-nullary constructor *)
              if argument_is_inline_record
              then inline_record_sexp name (map_to_value nested_map)
              else [%sexp_of: string * Sexp.t] (name, map_to_value nested_map)))
      | _ -> assert false)
  ;;
end

module Basic_for_deserializer = struct
  module Key = struct
    include String

    let create { Key.name; id = _ } ~key_kind:_ = name
    let matches t { Key.name; id = _ } = String.( = ) t name
  end

  module Value = Value

  let nested_map_of_value_exn (sexp : Sexp.t) =
    let inline_variant l =
      Nested_map.Map
        (Map.map
           ([%of_sexp: Sexp.t String.Map.t] (List l))
           ~f:(fun sexp -> Nested_map.Value sexp))
    in
    match sexp with
    | Atom name -> String.Map.singleton name (Nested_map.Map (Map.empty (module String)))
    | List [ Atom name; sexp' ] -> String.Map.singleton name (Nested_map.Value sexp')
    | List (Atom name :: l) -> String.Map.singleton name (inline_variant l)
    | List l ->
      List.map l ~f:(function
        | List [ Atom name; sexp ] -> name, Nested_map.Value sexp
        | List (Atom name :: l) -> name, inline_variant l
        | sexp -> Sexplib.Conv.of_sexp_error "Expected a variant" sexp)
      |> String.Map.of_alist_exn
  ;;
end

module For_serializer = Dictionary.Make_for_serializer (Basic_for_serializer)
module For_deserializer = Dictionary.Make_for_deserializer (Basic_for_deserializer)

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
