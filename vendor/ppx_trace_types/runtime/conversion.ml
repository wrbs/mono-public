open Core
include Conversion_intf
module%template M = Templated_portable.M [@mode p] [@@mode p = (portable, nonportable)]

module Or_portable = struct
  type 'a t =
    | Portable of 'a @@ portable
    | Nonportable of 'a
end

module With_portable : sig @@ portable
  type ('if_nonportable
       , 'if_portable)
       t :
       value mod contended with 'if_nonportable with 'if_portable

  val get : ('a, _) t -> 'a

  val%template get : (_, 'a) t @ portable -> 'a @ portable [@@mode portable]

  val portable
    :  if_portable:'b @ portable
    -> if_nonportable:'a @ portable
    -> ('a, 'b) t @ portable

  val nonportable : 'a -> ('a, _) t
end = struct
  type ('a, 'b) t : value mod contended with 'a with 'b =
    | Portable of
        { if_portable : 'b
        ; if_nonportable : 'a
        }
    | Nonportable of 'a

  let portable ~if_portable ~if_nonportable = Portable { if_nonportable; if_portable }
  let nonportable x = Nonportable x

  let get = function
    | Portable t -> t.if_nonportable
    | Nonportable f -> f
  ;;

  let%template get : _ t @ portable -> _ @ portable = function
    | Portable t -> t.if_portable
    | Nonportable _ -> assert false
  [@@mode portable]
  ;;
end

type ('a, 'which) t : value mod contended =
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
  (** [Return_immutable] is similar to [Return], but for returning values of
      known-immutable types. It is a small, but usually inconsequential, optimization to
      use [Return_immutable] rather than [Return] because the value is stored directly
      inline rather than being stored in a closure. *)
  | Map : ('a, deserializer) t * ('a -> 'b) -> ('b, deserializer) t
  | Disallow_unused_fields : ('a, deserializer) t -> ('a, deserializer) t

module%template Make_stable_with_one_parameter (M : One_format.S1 [@mode p]) = struct
  let%template make_all_formats (type a) (a : a All_formats.t @ p') : a M.t All_formats.t =
    let module A = (val (All_formats.unwrap [@mode p']) a) in
    let module N = struct
      type t = A.t M.t [@@deriving bin_io, sexp]
    end
    in
    (All_formats.wrap [@mode p']) (module N)
  [@@mode p' = (p, nonportable)]
  ;;
end
[@@mode p = (portable, nonportable)]

module Stable_with_one_parameter (M : One_format.S1) = struct
  include Make_stable_with_one_parameter (M)

  let make ~(here : [%call_pos]) t =
    Stable1
      ( t
      , With_portable.nonportable make_all_formats
      , Type_constructor_digest.of_binable1 (module M) here )
  ;;
end

module%template Stable_with_one_parameter (M : One_format.S1 [@mode portable]) = struct
  include Make_stable_with_one_parameter [@modality portable] (M)

  let make ~(here : [%call_pos]) t =
    Stable1
      ( t
      , With_portable.nonportable make_all_formats
      , Type_constructor_digest.of_binable1 (module M) here )
  ;;

  let%template[@mode portable] make ~(here : [%call_pos]) t =
    Stable1
      ( t
      , With_portable.portable
          ~if_portable:(make_all_formats [@mode portable])
          ~if_nonportable:make_all_formats
      , Type_constructor_digest.of_binable1 (module M) here )
  ;;
end
[@@mode portable]

module%template Make_stable_with_two_parameters (M : One_format.S2 [@mode p]) = struct
  let%template make_all_formats (type a b) (a : a All_formats.t) (b : b All_formats.t)
    : (a, b) M.t All_formats.t
    =
    let module A = (val (All_formats.unwrap [@mode p']) a) in
    let module B = (val (All_formats.unwrap [@mode p']) b) in
    let module N = struct
      type t = (A.t, B.t) M.t [@@deriving bin_io, sexp]
    end
    in
    (All_formats.wrap [@mode p']) (module N)
  [@@mode p' = (p, nonportable)]
  ;;
end
[@@mode p = (portable, nonportable)]

module Stable_with_two_parameters (M : One_format.S2) = struct
  include Make_stable_with_two_parameters (M)

  let make ~(here : [%call_pos]) t1 t2 =
    Stable2
      ( t1
      , t2
      , With_portable.nonportable make_all_formats
      , Type_constructor_digest.of_binable2 (module M) here )
  ;;
end

module%template Stable_with_two_parameters (M : One_format.S2 [@mode portable]) = struct
  include Make_stable_with_two_parameters [@modality portable] (M)

  let make ~(here : [%call_pos]) t1 t2 =
    Stable2
      ( t1
      , t2
      , With_portable.nonportable make_all_formats
      , Type_constructor_digest.of_binable2 (module M) here )
  ;;

  let%template[@mode portable] make ~(here : [%call_pos]) t1 t2 =
    Stable2
      ( t1
      , t2
      , With_portable.portable
          ~if_portable:(make_all_formats [@mode portable])
          ~if_nonportable:make_all_formats
      , Type_constructor_digest.of_binable2 (module M) here )
  ;;
end
[@@mode portable]

module%template Make_stable_with_three_parameters (M : One_format.S3 [@mode p]) = struct
  let%template make_all_formats
    (type a b c)
    (a : a All_formats.t)
    (b : b All_formats.t)
    (c : c All_formats.t)
    : (a, b, c) M.t All_formats.t
    =
    let module A = (val (All_formats.unwrap [@mode p']) a) in
    let module B = (val (All_formats.unwrap [@mode p']) b) in
    let module C = (val (All_formats.unwrap [@mode p']) c) in
    let module N = struct
      type t = (A.t, B.t, C.t) M.t [@@deriving bin_io, sexp]
    end
    in
    (All_formats.wrap [@mode p']) (module N)
  [@@mode p' = (p, nonportable)]
  ;;
end
[@@mode p = (portable, nonportable)]

module Stable_with_three_parameters (M : One_format.S3) = struct
  include Make_stable_with_three_parameters (M)

  let make ~(here : [%call_pos]) t1 t2 t3 =
    Stable3
      ( t1
      , t2
      , t3
      , With_portable.nonportable make_all_formats
      , Type_constructor_digest.of_binable3 (module M) here )
  ;;
end

module%template Stable_with_three_parameters (M : One_format.S3 [@mode portable]) = struct
  include Make_stable_with_three_parameters [@modality portable] (M)

  let make ~(here : [%call_pos]) t1 t2 t3 =
    Stable3
      ( t1
      , t2
      , t3
      , With_portable.nonportable make_all_formats
      , Type_constructor_digest.of_binable3 (module M) here )
  ;;

  let%template[@mode portable] make ~(here : [%call_pos]) t1 t2 t3 =
    Stable3
      ( t1
      , t2
      , t3
      , With_portable.portable
          ~if_portable:(make_all_formats [@mode portable])
          ~if_nonportable:make_all_formats
      , Type_constructor_digest.of_binable3 (module M) here )
  ;;
end
[@@mode portable]

module%template
  [@mode p = (portable, nonportable)]
  Templated (Arg : sig
    val apply_move_up
      :  (Key.t -> key_kind:Key_kind.t -> ('a, 'which) t Or_portable.t)
      -> Key.t
      -> key_kind:Key_kind.t
      -> ('a, 'which) t @ p
      @@ portable
  end) =
struct
  open struct
    module M = M [@mode p]
  end

  (* Define smart constructors. This forces [t] to satisfy the following invariants:

     + if [t] is [Move_down (t', _, _)], then [Move_up _] does not appear in [t'].

     + [Move_down] appears as close to the top as possible. For example,
       [Both (Move_down (t1, key, _), Move_down (t2, key, _))] never appears; instead,
       [Move_down (Both (t1, t2), key, _)] does, and similarly for the other recursive
       constructors. *)
  let rec map
    : type a b. (a, deserializer) t @ p -> f:(a -> b) @ p -> (b, deserializer) t @ p
    =
    fun t ~f ->
    match t with
    | Move_down (t, key, key_kind) -> move_down (map t ~f) ~key ~key_kind
    | _ -> Map (t, f)

  and lift : type a b. (a, serializer) t @ p -> f:(b -> a) @ p -> (b, serializer) t @ p =
    fun t ~f ->
    match t with
    | Move_down (t, key, key_kind) -> move_down (lift t ~f) ~key ~key_kind
    | _ -> Lift (t, f)

  and will_not_serialize_if_path_unknown
    : type a. (a, serializer) t @ p -> (a, serializer) t @ p
    = function
    | Move_down (t, key, key_kind) ->
      move_down (will_not_serialize_if_path_unknown t) ~key ~key_kind
    | t -> Will_not_serialize_if_path_unknown t

  and with_loc_for_one_sided
    : type a which. (a, which) t @ p -> Source_code_position.t -> (a, which) t @ p
    =
    fun t loc ->
    match t with
    | Move_down (t, key, key_kind) ->
      move_down (with_loc_for_one_sided t loc) ~key ~key_kind
    | _ -> With_loc_for_one_sided (t, loc)

  and both : type a b which. (a, which) t @ p -> (b, which) t @ p -> (a * b, which) t @ p =
    fun t1 t2 ->
    match t1, t2 with
    | Move_down (t1, key1, key1_kind), Move_down (t2, key2, key2_kind)
      when ([%compare.equal: Key.t] [@mode local]) key1 key2 ->
      ignore (key2_kind : Key_kind.t) (* not necessary for correctness *);
      move_down (both t1 t2) ~key:key1 ~key_kind:key1_kind
    | _ -> Both (t1, t2)

  and either
    : type a b which.
      (a, which) t @ p -> (b, which) t @ p -> ((a, b) Either.t, which) t @ p
    =
    fun t1 t2 ->
    match t1, t2 with
    | Move_down (t1, key1, key1_kind), Move_down (t2, key2, key2_kind)
      when ([%compare.equal: Key.t] [@mode local]) key1 key2 ->
      ignore (key2_kind : Key_kind.t) (* not necessary for correctness *);
      move_down (either t1 t2) ~key:key1 ~key_kind:key1_kind
    | _ -> Either (t1, t2)

  and any_or_all
    : type a which. (a, which) t list @ p -> which Any_or_all_arg.t -> (a, which) t @ p
    =
    fun t's any_or_all_arg ->
    match t's with
    | [] -> Any_or_all ([], any_or_all_arg)
    | t :: rest ->
      (match t with
       | Move_down (t, key, key_kind) ->
         if List.for_all rest ~f:(function
              | Move_down (_, key', key'_kind) ->
                ignore (key'_kind : Key_kind.t) (* not necessary for correctness *);
                ([%compare.equal: Key.t] [@mode local]) key key'
              | _ -> false)
         then (
           let rest =
             List.map (M.wrap_list rest) ~f:(fun t ->
               match M.unwrap t with
               | Move_down (t, _, _) -> t |> M.wrap
               | _ -> assert false)
             |> M.unwrap_list
           in
           move_down (any_or_all (t :: rest) any_or_all_arg) ~key ~key_kind)
         else Any_or_all (t's, any_or_all_arg)
       | _ -> Any_or_all (t's, any_or_all_arg))

  and contains_move_up : type a which. (a, which) t -> bool =
    fun t ->
    match t with
    | Lift (t, _) -> contains_move_up t
    | Will_not_serialize_if_path_unknown t -> contains_move_up t
    | Map (t, _) -> contains_move_up t
    | Both (t1, t2) -> contains_move_up t1 || contains_move_up t2
    | Either (t1, t2) -> contains_move_up t1 || contains_move_up t2
    | With_loc_for_one_sided (t, _) -> contains_move_up t
    | Move_up _ -> true
    | Any_or_all (t's, _) -> List.exists t's ~f:contains_move_up
    | Move_down _ -> false
    | Disallow_unused_fields _ -> false
    | Nothing -> false
    | Unit -> false
    | Stable _ -> false
    | Stable1 _ -> false
    | Stable2 _ -> false
    | Stable3 _ -> false
    | Return _ -> false
    | Return_immutable _ -> false

  and move_down
    : type a which. ?key_kind:_ -> (a, which) t @ p -> key:Key.t -> (a, which) t @ p
    =
    fun ?key_kind t ~key ->
    let key_kind =
      match key_kind with
      | Some x -> x
      | None -> { Key_kind.kind = Not_a_variant; sort_key = Float.of_int key.id }
    in
    if not (contains_move_up t)
    then Move_down (t, key, key_kind)
    else (
      match t with
      | Map (t, f) -> map (move_down t ~key ~key_kind) ~f
      | Lift (t, f) -> lift (move_down t ~key ~key_kind) ~f
      | Will_not_serialize_if_path_unknown t ->
        will_not_serialize_if_path_unknown (move_down t ~key ~key_kind)
      | With_loc_for_one_sided (t, loc) ->
        with_loc_for_one_sided (move_down t ~key ~key_kind) loc
      | Both (t1, t2) -> both (move_down t1 ~key ~key_kind) (move_down t2 ~key ~key_kind)
      | Either (t1, t2) ->
        either (move_down t1 ~key ~key_kind) (move_down t2 ~key ~key_kind)
      | Move_up f -> Arg.apply_move_up f key ~key_kind
      | Any_or_all (t's, arg) ->
        any_or_all
          (List.map (M.wrap_list t's) ~f:(fun t ->
             move_down (M.unwrap t) ~key ~key_kind |> M.wrap)
           |> M.unwrap_list)
          arg
      | Return _ -> assert false
      | Return_immutable _ -> assert false
      | Move_down _ -> assert false
      | Disallow_unused_fields _ -> assert false
      | Nothing -> assert false
      | Unit -> assert false
      | Stable _ -> assert false
      | Stable1 _ -> assert false
      | Stable2 _ -> assert false
      | Stable3 _ -> assert false)
  ;;

  let return_immutable x = Return_immutable x
  let return_thunk f = Return f

  let disallow_unused_fields
    (type a)
    ?(recurse_into_stable_constructors = true)
    (t : (a, deserializer) t @ p)
    =
    if not recurse_into_stable_constructors
    then Disallow_unused_fields t
    else (
      let rec loop : type a. (a, deserializer) t @ p -> (a, deserializer) t @ p =
        fun t ->
        match t with
        | Map (t, f) -> Map (loop t, f)
        | With_loc_for_one_sided (t, loc) -> With_loc_for_one_sided (loop t, loc)
        | Both (t1, t2) -> Both (loop t1, loop t2)
        | Either (t1, t2) -> Either (loop t1, loop t2)
        | Any_or_all (t's, arg) ->
          Any_or_all
            ( List.map (M.wrap_list t's) ~f:(fun t -> loop (M.unwrap t) |> M.wrap)
              |> M.unwrap_list
            , arg )
        | Move_down (t, key, key_kind) -> Move_down (loop t, key, key_kind)
        | Disallow_unused_fields t -> Disallow_unused_fields (loop t)
        | Stable1 (t, f, digest) -> Stable1 (Disallow_unused_fields (loop t), f, digest)
        | Stable2 (t1, t2, f, digest) ->
          Stable2
            (Disallow_unused_fields (loop t1), Disallow_unused_fields (loop t2), f, digest)
        | Stable3 (t1, t2, t3, f, digest) ->
          Stable3
            ( Disallow_unused_fields (loop t1)
            , Disallow_unused_fields (loop t2)
            , Disallow_unused_fields (loop t3)
            , f
            , digest )
        | Stable _ | Nothing | Unit | Move_up _ | Return _ | Return_immutable _ -> t
      in
      Disallow_unused_fields (loop t))
  ;;

  let recursively_remove_deserialization_requirement (t : (_, serializer) t) =
    let rec loop : type a. (a, serializer) t @ p -> (a, serializer) t @ p =
      fun t ->
      match t with
      | Both (serializer1, serializer2) -> Both (loop serializer1, loop serializer2)
      | Either (serializer1, serializer2) -> Either (loop serializer1, loop serializer2)
      | Move_down (serializer, key, key_kind) -> Move_down (loop serializer, key, key_kind)
      | Any_or_all (t's, arg) ->
        Any_or_all
          ( List.map (M.wrap_list t's) ~f:(fun t -> loop (M.unwrap t) |> M.wrap)
            |> M.unwrap_list
          , arg )
      | With_loc_for_one_sided (serializer, here) ->
        With_loc_for_one_sided (loop serializer, here)
      | Stable1 (serializer, f, digest) ->
        Stable1 (remove_deserialization_requirement serializer, f, digest)
      | Stable2 (serializer1, serializer2, f, digest) ->
        Stable2
          ( remove_deserialization_requirement serializer1
          , remove_deserialization_requirement serializer2
          , f
          , digest )
      | Stable3 (serializer1, serializer2, serializer3, f, digest) ->
        Stable3
          ( remove_deserialization_requirement serializer1
          , remove_deserialization_requirement serializer2
          , remove_deserialization_requirement serializer3
          , f
          , digest )
      | Lift (serializer, f) -> Lift (loop serializer, f)
      | Will_not_serialize_if_path_unknown serializer ->
        Will_not_serialize_if_path_unknown (loop serializer)
      | Stable _ | Nothing | Unit | Move_up _ -> t
    and remove_deserialization_requirement
      : type a. (a, serializer) t @ p -> (a, serializer) t @ p
      =
      fun t ->
      Any_or_all
        ( [ loop t ]
        , Deserialization_requirements
            { for_all_deserializers = No_requirement
            ; for_current_deserializers = All_must_be_deserialized
            } )
    in
    remove_deserialization_requirement t
  ;;
end

let nothing = Nothing
let unit = Unit
let return x = Return (fun () -> x)

let%template stable ~(here : [%call_pos]) m = Stable ((One_format.wrap [@mode p]) m, here)
[@@mode p = (portable, nonportable)]
;;

include Templated (struct
    let apply_move_up f key ~key_kind =
      match (f key ~key_kind : _ Or_portable.t) with
      | Portable p -> p
      | Nonportable p -> p
    ;;
  end)

let move_up f = Move_up (fun key ~key_kind -> Nonportable (f key ~key_kind))
let ( !^ ) t = Move_up (fun _ ~key_kind:_ -> Nonportable t)

include%template struct
  open Templated [@mode portable] (struct
      let apply_move_up f key ~key_kind =
        match (f key ~key_kind : _ Or_portable.t) with
        | Portable p -> p
        | Nonportable _ -> assert false
      ;;
    end)

  (* The bindings below this point are mangled according to the scheme for the [portable]
     mode. *)
  [@@@mode.default p = portable]

  let move_up f = Move_up (fun key ~key_kind -> Portable (f key ~key_kind))
  let ( !^ ) t = Move_up (fun _ ~key_kind:_ -> Portable t)
  let return_immutable = return_immutable
  let return_thunk = return_thunk
  let move_down = move_down
  let both = both
  let either = either
  let lift = lift
  let disallow_unused_fields = disallow_unused_fields
  let map = map
  let any_or_all = any_or_all
  let with_loc_for_one_sided = with_loc_for_one_sided
  let will_not_serialize_if_path_unknown = will_not_serialize_if_path_unknown

  let recursively_remove_deserialization_requirement =
    recursively_remove_deserialization_requirement
  ;;
end
