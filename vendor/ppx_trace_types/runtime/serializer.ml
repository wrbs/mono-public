open Core
include Conversion
module%template M = Templated_portable.M [@mode p] [@@mode p = (portable, nonportable)]

type nonrec 'a t = ('a, serializer) t
type 'a dict_m = (module Dictionary.For_serializer.S with type t = 'a)

let rec serialize : type a dict. a t -> dict dict_m -> a -> dict =
  fun t (module N : Dictionary.For_serializer.S with type t = dict) a ->
  match t with
  | Stable (m, _) ->
    let (module M) = One_format.unwrap m in
    N.of_value (N.Value.serialize (All_formats.stable (module M)) a)
  | Move_down (t, key, key_kind) ->
    N.singleton (N.Key.create key ~key_kind) (serialize t (module N) a)
  | Both (t1, t2) ->
    (* Calling an [_exn] function is ok here, since the fact that this function does not
       actually raise an exception in context is checked by the shape check. *)
    N.merge_recursively_exn
      [ serialize t1 (module N) (fst a); serialize t2 (module N) (snd a) ]
  | Any_or_all (t's, _) ->
    (* Calling an [_exn] function is ok here, for the same reason that it is in [both]. *)
    N.merge_recursively_exn (List.map t's ~f:(fun t -> serialize t (module N) a))
  | Either (t1, t2) ->
    (match a with
     | First x1 -> serialize t1 (module N) x1
     | Second x2 -> serialize t2 (module N) x2)
  | Move_up _ ->
    failwith
      "Moved up too far.  If this serializer passed the Trace Types node check, this is \
       a Trace Types bug.  If not, e.g., it's being called via \
       [Trace_types.unstable_sexp_of], then it's being used in too shallow a context, \
       such as if [unstable_sexp_of] is called at the same level as \
       [Trace_types.Drop_default.Custom]."
  | Unit -> N.empty
  | Nothing -> Nothing.unreachable_code a
  | Lift (t, f) -> serialize t (module N) (f a)
  | Will_not_serialize_if_path_unknown t -> serialize t (module N) a
  | Stable1 (t, f, _) ->
    let f = With_portable.get f in
    N.of_value (N.Value.serialize (f (to_all_formats t) |> All_formats.unwrap) a)
  | Stable2 (t1, t2, f, _) ->
    let f = With_portable.get f in
    N.of_value
      (N.Value.serialize
         (f (to_all_formats t1) (to_all_formats t2) |> All_formats.unwrap)
         a)
  | Stable3 (t1, t2, t3, f, _) ->
    let f = With_portable.get f in
    N.of_value
      (N.Value.serialize
         (f (to_all_formats t1) (to_all_formats t2) (to_all_formats t3)
          |> All_formats.unwrap)
         a)
  | With_loc_for_one_sided (t, _) -> serialize t (module N) a

and run
  : type a value.
    (module Dictionary.For_serializer.S with type Value.t = value) -> a t -> a -> value
  =
  fun (module N) t a -> N.to_value (serialize t (module N) a)

and to_all_formats : type a. a t -> a All_formats.t =
  fun t ->
  let module A = struct
    type t = a

    include (
      (val Binable_of_binable.create
             String.bin_t
             ~to_binable:(fun a -> run (Binio_dictionary.get_for_serializer ()) t a)
             ~of_binable:(fun _ -> assert false)) :
        Binable.S with type t := a)

    include (
      (val Sexpable_of_sexpable.create
             ~sexp_of_sexpable:Fn.id
             ~sexpable_of_sexp:Fn.id
             ~to_sexpable:(fun a -> run (Sexp_dictionary.get_for_serializer ()) t a)
             ~of_sexpable:(fun _ -> assert false)) :
        Sexpable.S with type t := a)
  end
  in
  All_formats.wrap (module A)
;;

let%template[@mode p = (portable, nonportable)] all
  ?(deserialization_requirement =
    Deserialization_requirement.At_least_one_must_be_deserialized)
  ?(deserialization_requirement_for_current_deserializers =
    `Only_first_serializer_must_be_deserialized)
  (t's @ p)
  =
  let module M = M [@mode p] in
  let t's =
    match deserialization_requirement_for_current_deserializers with
    | `Only_first_serializer_must_be_deserialized ->
      List.mapi (M.wrap_list t's) ~f:(fun i t ->
        let t = M.unwrap t in
        let deserialization_requirement_for_current_deserializers
          : Deserialization_requirement.t
          =
          if i = 0 then All_must_be_deserialized else No_requirement
        in
        (any_or_all [@mode p])
          [ t ]
          (Deserialization_requirements
             { for_all_deserializers = All_must_be_deserialized
             ; for_current_deserializers =
                 deserialization_requirement_for_current_deserializers
             })
        |> M.wrap)
      |> M.unwrap_list
    | `Other _ -> t's
  in
  let deserialization_requirement_for_current_deserializers
    : Deserialization_requirement.t
    =
    match deserialization_requirement_for_current_deserializers with
    | `Only_first_serializer_must_be_deserialized -> All_must_be_deserialized
    | `Other x -> x
  in
  (any_or_all [@mode p])
    t's
    (Deserialization_requirements
       { for_all_deserializers = deserialization_requirement
       ; for_current_deserializers = deserialization_requirement_for_current_deserializers
       })
;;

module Untyped = struct
  module Stable = struct
    module V1 = struct
      type t =
        | Both of t * t
        | Either of t * t
        | Move_down of t * Key.Stable.V1.t
        | Move_up
        | All of t list
        | Nothing
        | Unit_dictionary
        | Atom of t list * Type_constructor_digest.Stable.V1.t
        | Lift of t
      [@@deriving bin_io, compare ~localize, sexp, stable_variant]
    end

    module V2 = struct
      type t =
        | Both of t * t
        | Either of t * t
        | Move_down of t * Key.Stable.V1.t
        | Move_up
        | All of t list * Deserialization_requirement.Stable.V1.t
        | Nothing
        | Unit_dictionary
        | Atom of t list * Type_constructor_digest.Stable.V1.t
        | Lift of t
      [@@deriving
        bin_io
        , compare ~localize
        , sexp
        , stable_variant
            ~version:V1.t
            ~modify:[ Both; Either; Move_down; All; Atom; Lift ]]

      let rec of_v1 v1 =
        of_V1_t
          v1
          ~modify_Both:(fun t1 t2 -> Both (of_v1 t1, of_v1 t2))
          ~modify_Either:(fun t1 t2 -> Either (of_v1 t1, of_v1 t2))
          ~modify_Move_down:(fun t key -> Move_down (of_v1 t, key))
          ~modify_All:(fun t's -> All (List.map ~f:of_v1 t's, No_requirement))
          ~modify_Atom:(fun t's digest -> Atom (List.map t's ~f:of_v1, digest))
          ~modify_Lift:(fun t -> Lift (of_v1 t))
      ;;

      let rec to_v1_exn t =
        to_V1_t
          t
          ~modify_Both:(fun t1 t2 -> Both (to_v1_exn t1, to_v1_exn t2))
          ~modify_Either:(fun t1 t2 -> Either (to_v1_exn t1, to_v1_exn t2))
          ~modify_Move_down:(fun t key -> Move_down (to_v1_exn t, key))
          ~modify_All:(fun t's deserialization_requirement ->
            match deserialization_requirement with
            | All_must_be_deserialized | At_least_one_must_be_deserialized ->
              failwith "Cannot downgrade deserialization requirement"
            | No_requirement -> All (List.map t's ~f:to_v1_exn))
          ~modify_Atom:(fun t's digest -> Atom (List.map t's ~f:to_v1_exn, digest))
          ~modify_Lift:(fun t -> Lift (to_v1_exn t))
      ;;
    end

    module V3 = struct
      type t =
        | Both of t * t
        | Either of t * t
        | With_loc_for_one_sided of t * Source_code_position.Stable.V1.t
        | Move_down of t * Key.Stable.V1.t
        | Move_up
        | All of t list * Deserialization_requirement.Stable.V1.t
        | Nothing
        | Unit_dictionary
        | Atom of t list * Type_constructor_digest.Stable.V1.t
        | Lift of t
      [@@deriving
        bin_io
        , compare ~localize
        , sexp
        , stable_variant
            ~version:V2.t
            ~modify:[ Both; Either; Move_down; All; Atom; Lift ]
            ~remove:[ With_loc_for_one_sided ]]

      let rec of_v2 v2 =
        of_V2_t
          v2
          ~modify_Both:(fun t1 t2 -> Both (of_v2 t1, of_v2 t2))
          ~modify_Either:(fun t1 t2 -> Either (of_v2 t1, of_v2 t2))
          ~modify_Move_down:(fun t key -> Move_down (of_v2 t, key))
          ~modify_All:(fun t's deserialization_requirement ->
            All (List.map ~f:of_v2 t's, deserialization_requirement))
          ~modify_Atom:(fun t's digest -> Atom (List.map t's ~f:of_v2, digest))
          ~modify_Lift:(fun t -> Lift (of_v2 t))
      ;;

      let rec to_v2_exn t =
        to_V2_t
          t
          ~modify_Both:(fun t1 t2 -> Both (to_v2_exn t1, to_v2_exn t2))
          ~modify_Either:(fun t1 t2 -> Either (to_v2_exn t1, to_v2_exn t2))
          ~modify_Move_down:(fun t key -> Move_down (to_v2_exn t, key))
          ~modify_All:(fun t's deserialization_requirement ->
            All (List.map t's ~f:to_v2_exn, deserialization_requirement))
          ~modify_Atom:(fun t's digest -> Atom (List.map t's ~f:to_v2_exn, digest))
          ~modify_Lift:(fun t -> Lift (to_v2_exn t))
          ~remove_With_loc_for_one_sided:(fun _ _ ->
            failwith "Cannot downgrade [With_loc_for_one_sided]")
      ;;
    end

    module V4 = struct
      type t =
        | Both of t * t
        | Either of t * t
        | With_loc_for_one_sided of t * Source_code_position.Stable.V1.t
        | Move_down of t * Key.Stable.V1.t
        | Move_up
        | All of t list * Deserialization_requirements.Stable.V1.t
        | Nothing
        | Unit
        | Atom of t list * Type_constructor_digest.Stable.V1.t
        | Lift of t
      [@@deriving bin_io, compare ~localize, sexp]

      (* Not sure why, but I couldn't get [stable_variant] to work here. *)

      let rec of_v3 (v3 : V3.t) =
        match v3 with
        | Both (t1, t2) -> Both (of_v3 t1, of_v3 t2)
        | Either (t1, t2) -> Either (of_v3 t1, of_v3 t2)
        | With_loc_for_one_sided (t, loc) -> With_loc_for_one_sided (of_v3 t, loc)
        | Move_down (t, key) -> Move_down (of_v3 t, key)
        | Move_up -> Move_up
        | All (t's, deserialization_requirement) ->
          All
            ( List.map t's ~f:of_v3
            , { for_all_deserializers = deserialization_requirement
              ; for_current_deserializers = All_must_be_deserialized
              } )
        | Nothing -> Nothing
        | Unit_dictionary -> Unit
        | Atom (t's, digest) -> Atom (List.map t's ~f:of_v3, digest)
        | Lift t -> Lift (of_v3 t)
      ;;

      let rec to_v3 t : V3.t =
        match t with
        | Both (t1, t2) -> Both (to_v3 t1, to_v3 t2)
        | Either (t1, t2) -> Either (to_v3 t1, to_v3 t2)
        | With_loc_for_one_sided (t, loc) -> With_loc_for_one_sided (to_v3 t, loc)
        | Move_down (t, key) -> Move_down (to_v3 t, key)
        | Move_up -> Move_up
        | All (t's, deserialization_requirements) ->
          All (List.map t's ~f:to_v3, deserialization_requirements.for_all_deserializers)
        | Nothing -> Nothing
        | Unit -> Unit_dictionary
        | Atom (t's, digest) -> Atom (List.map t's ~f:to_v3, digest)
        | Lift t -> Lift (to_v3 t)
      ;;
    end

    module V5 = struct
      type t =
        | Both of t * t
        | Either of t * t
        | With_loc_for_one_sided of t * Source_code_position.Stable.V1.t
        | Move_down of t * Key.Stable.V1.t
        | Move_up
        | All of t list * Deserialization_requirements.Stable.V1.t
        | Nothing
        | Unit
        | Atom of t list * Type_constructor_digest.Stable.V1.t
        | Lift of t
        | Will_not_serialize_if_path_unknown of t
      [@@deriving bin_io, compare ~localize, sexp]

      let rec of_v4 (v4 : V4.t) =
        match v4 with
        | Both (t1, t2) -> Both (of_v4 t1, of_v4 t2)
        | Either (t1, t2) -> Either (of_v4 t1, of_v4 t2)
        | With_loc_for_one_sided (t, loc) -> With_loc_for_one_sided (of_v4 t, loc)
        | Move_down (t, key) -> Move_down (of_v4 t, key)
        | Move_up -> Move_up
        | All (t's, deserialization_requirement) ->
          All (List.map t's ~f:of_v4, deserialization_requirement)
        | Nothing -> Nothing
        | Unit -> Unit
        | Atom (t's, digest) -> Atom (List.map t's ~f:of_v4, digest)
        | Lift t -> Lift (of_v4 t)
      ;;

      let rec to_v4_exn t : V4.t =
        match t with
        | Both (t1, t2) -> Both (to_v4_exn t1, to_v4_exn t2)
        | Either (t1, t2) -> Either (to_v4_exn t1, to_v4_exn t2)
        | With_loc_for_one_sided (t, loc) -> With_loc_for_one_sided (to_v4_exn t, loc)
        | Move_down (t, key) -> Move_down (to_v4_exn t, key)
        | Move_up -> Move_up
        | All (t's, deserialization_requirements) ->
          All (List.map t's ~f:to_v4_exn, deserialization_requirements)
        | Nothing -> Nothing
        | Unit -> Unit
        | Atom (t's, digest) -> Atom (List.map t's ~f:to_v4_exn, digest)
        | Lift t -> Lift (to_v4_exn t)
        | Will_not_serialize_if_path_unknown _ ->
          failwith "Cannot downgrade [Will_not_serialize_if_path_unknown]"
      ;;
    end
  end

  include Stable.V5
end

let rec untyped : type a. a t -> Untyped.t = function
  | Both (t1, t2) -> Both (untyped t1, untyped t2)
  | Either (t1, t2) -> Either (untyped t1, untyped t2)
  | With_loc_for_one_sided (t, loc) -> With_loc_for_one_sided (untyped t, loc)
  | Move_down (t, key, _) -> Move_down (untyped t, key)
  | Move_up _ -> Move_up
  | Any_or_all (t's, Deserialization_requirements d) -> All (List.map t's ~f:untyped, d)
  | Nothing -> Nothing
  | Unit -> Unit
  | Stable (m, used_at) ->
    let (module M) = One_format.unwrap m in
    Atom ([], Type_constructor_digest.of_binable (module M) used_at)
  | Stable1 (t1, _, type_constructor_digest) ->
    Atom ([ untyped t1 ], type_constructor_digest)
  | Stable2 (t1, t2, _, type_constructor_digest) ->
    Atom ([ untyped t1; untyped t2 ], type_constructor_digest)
  | Stable3 (t1, t2, t3, _, type_constructor_digest) ->
    Atom ([ untyped t1; untyped t2; untyped t3 ], type_constructor_digest)
  | Lift (t, _) -> Lift (untyped t)
  | Will_not_serialize_if_path_unknown t -> Will_not_serialize_if_path_unknown (untyped t)
;;

module Private = struct
  let run = run
end
