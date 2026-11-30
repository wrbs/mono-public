open Core
open Or_error.Let_syntax
include Conversion

type nonrec 'a t = ('a, deserializer) t
type 'a dict_m = (module Dictionary.For_deserializer.S with type t = 'a)

(* [With_used_fields] is used to keep track of what fields have been looked at for the
   case where we want to raise on unused fields. *)
module With_used_fields = struct
  module T = struct
    type 'a t =
      { value : 'a
      ; used_fields : Path.Set.t
      }
  end

  include T
  include Higher_kinded.Make (T)
end

(* This gadt is used to to avoid paying the penalty of tracking used fields in the case
   where we're *not* raising on unused fields. *)
module Unused_fields_requirement = struct
  type _ t =
    | Allow_unused_fields : Higher_kinded.Ident.higher_kinded t
    | Disallow_unused_fields : With_used_fields.higher_kinded t
end

(* For brevity, introduce some abbreviations. Note that all [inject] and [project]
   functions are in fact the identity under the hood. *)
module I = struct
  open Higher_kinded.Ident

  let inject = inject
  let project = project
end

module W = struct
  open With_used_fields

  let inject = inject
  let project = project
end

let rec deserialize
  : type a dict witness1.
    a t
    -> dict dict_m
    -> dict Or_error.t
    -> unused_fields_requirement:witness1 Unused_fields_requirement.t
    -> (a, witness1) Higher_kinded.t1 Or_error.t
  =
  fun t
    (module N : Dictionary.For_deserializer.S with type t = dict)
    dict
    ~unused_fields_requirement ->
  match t with
  | Disallow_unused_fields t ->
    let%bind dict in
    let%bind result =
      deserialize t (module N) (Ok dict) ~unused_fields_requirement:Disallow_unused_fields
    in
    let result = W.project result in
    let unused_paths =
      List.filter (N.all_paths dict) ~f:(fun path ->
        not
          (Set.exists result.used_fields ~f:(fun used_path ->
             match Path.for_all2 path used_path ~f:N.Key.matches with
             | Ok x -> x
             | Unequal_lengths -> false)))
    in
    if List.is_empty unused_paths
    then
      Ok
        ((match unused_fields_requirement with
          | Allow_unused_fields -> I.inject result.value
          | Disallow_unused_fields -> W.inject result)
         : (a, witness1) Higher_kinded.t1)
    else (
      let unused_paths =
        List.map unused_paths ~f:(fun path ->
          List.map path ~f:(fun key -> Sexp.to_string (N.Key.sexp_of_t key))
          |> String.concat ~sep:".")
      in
      error_s
        [%message "unused paths, perhaps misspelled?" ~_:(unused_paths : string list)])
  | Return f -> deserialize_return (f ()) ~unused_fields_requirement |> Ok
  | Return_immutable x -> deserialize_return x ~unused_fields_requirement |> Ok
  | Map (t, f) ->
    Or_error.map
      (deserialize t (module N) dict ~unused_fields_requirement)
      ~f:(fun x : (a, witness1) Higher_kinded.t1 ->
        match unused_fields_requirement with
        | Allow_unused_fields -> I.inject (f (I.project x))
        | Disallow_unused_fields ->
          let x = W.project x in
          W.inject { value = f x.value; used_fields = x.used_fields })
  | Both (t1, t2) ->
    Or_error.map2
      (deserialize t1 (module N) dict ~unused_fields_requirement)
      (deserialize t2 (module N) dict ~unused_fields_requirement)
      ~f:(fun x1 x2 : (a, witness1) Higher_kinded.t1 ->
        match unused_fields_requirement with
        | Allow_unused_fields -> I.inject (I.project x1, I.project x2)
        | Disallow_unused_fields ->
          let x1 = W.project x1 in
          let x2 = W.project x2 in
          W.inject
            { value = x1.value, x2.value
            ; used_fields = Set.union x1.used_fields x2.used_fields
            })
  | Stable (m, _used_at) ->
    let (module M) = One_format.unwrap m in
    let%bind dict in
    let value =
      N.Value.deserialize (All_formats.stable (module M)) (N.to_value_exn dict)
    in
    let injected : (a, witness1) Higher_kinded.t1 =
      match unused_fields_requirement with
      | Allow_unused_fields -> I.inject value
      | Disallow_unused_fields ->
        W.inject { value; used_fields = Path.Set.singleton (Path.empty ()) }
    in
    Ok injected
  | Move_down (t, key, key_kind) ->
    (* Note that this corresponds to the proposition below: The [let%bind dict = dict]
       means that the path [[]] is required to exist (as checked by the proposition) and
       we also require the proposition recursively implied by [deserialize t] to hold with
       the dictionary at [key] (if it exists).

       (This correspondence is explicitly spelled in this case in particular because there
       have been two(!) bugs keeping the runtime of this case and its proposition in sync
       correctly.) *)
    let%bind dict in
    let result =
      deserialize
        t
        (module N)
        (N.find dict (N.Key.create key ~key_kind))
        ~unused_fields_requirement
    in
    ((match unused_fields_requirement with
      | Allow_unused_fields -> result
      | Disallow_unused_fields ->
        Result.map result ~f:(fun x ->
          let x = W.project x in
          W.inject
            { value = x.value
            ; used_fields =
                Set.add
                  (Path.Set.map x.used_fields ~f:(fun path -> Path.cons key path))
                  (Path.empty ())
            }))
     : (a, witness1) Higher_kinded.t1 Or_error.t)
  | Either (t1, t2) ->
    (match deserialize t1 (module N) dict ~unused_fields_requirement with
     | Ok x ->
       (match unused_fields_requirement with
        | Allow_unused_fields -> Ok (I.inject (First (I.project x)))
        | Disallow_unused_fields ->
          let x = W.project x in
          Ok (W.inject { value = First x.value; used_fields = x.used_fields }))
     | Error e1 ->
       (match deserialize t2 (module N) dict ~unused_fields_requirement with
        | Ok x ->
          (match unused_fields_requirement with
           | Allow_unused_fields -> Ok (I.inject (Second (I.project x)))
           | Disallow_unused_fields ->
             let x = W.project x in
             Ok (W.inject { value = Second x.value; used_fields = x.used_fields }))
        | Error e2 -> Error (Error.of_list [ e1; e2 ])))
  | Any_or_all (t's, _) ->
    Or_error.find_map_ok t's ~f:(fun t ->
      deserialize t (module N) dict ~unused_fields_requirement)
  | Move_up _ -> error_s [%message "moved out of the dictionary"]
  | Unit ->
    let%bind _ = dict in
    ((match unused_fields_requirement with
      | Allow_unused_fields -> Ok (I.inject ())
      | Disallow_unused_fields ->
        Ok (W.inject { value = (); used_fields = Path.Set.singleton (Path.empty ()) }))
     : (a, witness1) Higher_kinded.t1 Or_error.t)
  | Nothing -> error_s [%message "cannot deserialize a Nothing.t"]
  | Stable1 (t, f, _) ->
    let%bind dict in
    let f = With_portable.get f in
    let value =
      N.Value.deserialize
        (f (to_all_formats t) |> All_formats.unwrap)
        (N.to_value_exn dict)
    in
    ((match unused_fields_requirement with
      | Allow_unused_fields -> Ok (I.inject value)
      | Disallow_unused_fields ->
        Ok (W.inject { value; used_fields = Path.Set.singleton (Path.empty ()) }))
     : (a, witness1) Higher_kinded.t1 Or_error.t)
  | Stable2 (t1, t2, f, _) ->
    let%bind dict in
    let f = With_portable.get f in
    let value =
      N.Value.deserialize
        (f (to_all_formats t1) (to_all_formats t2) |> All_formats.unwrap)
        (N.to_value_exn dict)
    in
    ((match unused_fields_requirement with
      | Allow_unused_fields -> Ok (I.inject value)
      | Disallow_unused_fields ->
        Ok (W.inject { value; used_fields = Path.Set.singleton (Path.empty ()) }))
     : (a, witness1) Higher_kinded.t1 Or_error.t)
  | Stable3 (t1, t2, t3, f, _) ->
    let%bind dict in
    let f = With_portable.get f in
    let value =
      N.Value.deserialize
        (f (to_all_formats t1) (to_all_formats t2) (to_all_formats t3)
         |> All_formats.unwrap)
        (N.to_value_exn dict)
    in
    ((match unused_fields_requirement with
      | Allow_unused_fields -> Ok (I.inject value)
      | Disallow_unused_fields ->
        Ok (W.inject { value; used_fields = Path.Set.singleton (Path.empty ()) }))
     : (a, witness1) Higher_kinded.t1 Or_error.t)
  | With_loc_for_one_sided (t, _) ->
    deserialize t (module N) dict ~unused_fields_requirement

and deserialize_return
  : type a witness1.
    a
    -> unused_fields_requirement:witness1 Unused_fields_requirement.t
    -> (a, witness1) Higher_kinded.t1
  =
  fun x ~unused_fields_requirement ->
  match unused_fields_requirement with
  | Allow_unused_fields -> I.inject x
  | Disallow_unused_fields -> W.inject { value = x; used_fields = Path.empty_set () }

and run
  : type a value.
    (module Dictionary.For_deserializer.S with type Value.t = value)
    -> a t
    -> value
    -> a Or_error.t
  =
  fun (module N) t value ->
  let%map result =
    deserialize
      t
      (module N)
      (Ok (N.of_value value))
      ~unused_fields_requirement:Allow_unused_fields
  in
  I.project result

and to_all_formats : type a. a t -> a All_formats.t =
  fun t ->
  let module A = struct
    type t = a

    include (
      (val Binable_of_binable.create
             String.bin_t
             ~of_binable:(fun s ->
               ok_exn (run (Binio_dictionary.get_for_deserializer ()) t s))
             ~to_binable:(fun _ -> assert false)) :
        Binable.S with type t := a)

    include (
      (val Sexpable_of_sexpable.create
             ~sexp_of_sexpable:Fn.id
             ~sexpable_of_sexp:Fn.id
             ~of_sexpable:(fun s ->
               ok_exn (run (Sexp_dictionary.get_for_deserializer ()) t s))
             ~to_sexpable:(fun _ -> assert false)) :
        Sexpable.S with type t := a)
  end
  in
  All_formats.wrap (module A)
;;

let%template any t's = (any_or_all [@mode p]) t's Unit
[@@mode p = (portable, nonportable)]
;;

let with_old t ~old = map (both t (any [ old; return () ])) ~f:(fun (t, ()) -> t)

module Untyped = struct
  module Stable = struct
    module V1 = struct
      type t =
        | Both of t * t
        | Either of t * t
        | Move_down of t * Key.Stable.V1.t
        | Move_up
        | Any of t list
        | Nothing
        | Unit_dictionary
        | Atom of t list * Type_constructor_digest.Stable.V1.t
        | Return
        | Map of t
      [@@deriving bin_io, compare ~localize, sexp, stable_variant]
    end

    module V2 = struct
      type t =
        | Both of t * t
        | Either of t * t
        | With_loc_for_one_sided of t * Source_code_position.Stable.V1.t
        | Move_down of t * Key.Stable.V1.t
        | Move_up
        | Any of t list
        | Nothing
        | Unit_dictionary
        | Atom of t list * Type_constructor_digest.Stable.V1.t
        | Return
        | Map of t
      [@@deriving
        bin_io
        , compare ~localize
        , sexp
        , stable_variant
            ~version:V1.t
            ~modify:[ Both; Either; Move_down; Any; Atom; Map ]
            ~remove:[ With_loc_for_one_sided ]]

      let rec of_v1 v1 =
        of_V1_t
          v1
          ~modify_Both:(fun t1 t2 -> Both (of_v1 t1, of_v1 t2))
          ~modify_Either:(fun t1 t2 -> Either (of_v1 t1, of_v1 t2))
          ~modify_Move_down:(fun t key -> Move_down (of_v1 t, key))
          ~modify_Any:(fun t's -> Any (List.map ~f:of_v1 t's))
          ~modify_Atom:(fun t's digest -> Atom (List.map t's ~f:of_v1, digest))
          ~modify_Map:(fun t -> Map (of_v1 t))
      ;;

      let rec to_v1_exn t =
        to_V1_t
          t
          ~modify_Both:(fun t1 t2 -> Both (to_v1_exn t1, to_v1_exn t2))
          ~modify_Either:(fun t1 t2 -> Either (to_v1_exn t1, to_v1_exn t2))
          ~modify_Move_down:(fun t key -> Move_down (to_v1_exn t, key))
          ~modify_Any:(fun t's -> Any (List.map t's ~f:to_v1_exn))
          ~modify_Atom:(fun t's digest -> Atom (List.map t's ~f:to_v1_exn, digest))
          ~modify_Map:(fun t -> Map (to_v1_exn t))
          ~remove_With_loc_for_one_sided:(fun _ _ ->
            failwith "Cannot downgrade [With_loc_for_one_sided]")
      ;;
    end

    module V3 = struct
      type t =
        | Both of t * t
        | Either of t * t
        | With_loc_for_one_sided of t * Source_code_position.Stable.V1.t
        | Move_down of t * Key.Stable.V1.t
        | Move_up
        | Any of t list
        | Nothing
        | Unit_dictionary
        | Atom of t list * Type_constructor_digest.Stable.V1.t
        | Return
        | Map of t
        | Disallow_unused_fields of t
      [@@deriving
        bin_io
        , compare ~localize
        , sexp
        , stable_variant
            ~version:V2.t
            ~modify:[ Both; Either; Move_down; Any; Atom; Map; With_loc_for_one_sided ]
            ~remove:[ Disallow_unused_fields ]]

      let rec of_v2 v1 =
        of_V2_t
          v1
          ~modify_Both:(fun t1 t2 -> Both (of_v2 t1, of_v2 t2))
          ~modify_Either:(fun t1 t2 -> Either (of_v2 t1, of_v2 t2))
          ~modify_Move_down:(fun t key -> Move_down (of_v2 t, key))
          ~modify_Any:(fun t's -> Any (List.map ~f:of_v2 t's))
          ~modify_Atom:(fun t's digest -> Atom (List.map t's ~f:of_v2, digest))
          ~modify_Map:(fun t -> Map (of_v2 t))
          ~modify_With_loc_for_one_sided:(fun t loc ->
            With_loc_for_one_sided (of_v2 t, loc))
      ;;

      let rec to_v2_exn t =
        to_V2_t
          t
          ~modify_Both:(fun t1 t2 -> Both (to_v2_exn t1, to_v2_exn t2))
          ~modify_Either:(fun t1 t2 -> Either (to_v2_exn t1, to_v2_exn t2))
          ~modify_Move_down:(fun t key -> Move_down (to_v2_exn t, key))
          ~modify_Any:(fun t's -> Any (List.map t's ~f:to_v2_exn))
          ~modify_Atom:(fun t's digest -> Atom (List.map t's ~f:to_v2_exn, digest))
          ~modify_Map:(fun t -> Map (to_v2_exn t))
          ~modify_With_loc_for_one_sided:(fun t loc ->
            With_loc_for_one_sided (to_v2_exn t, loc))
          ~remove_Disallow_unused_fields:(fun _ ->
            failwith "Cannot downgrade [Disallow_unused_fields]")
      ;;
    end
  end

  include Stable.V3
end

let rec untyped : type a. a t -> Untyped.t = function
  | Both (t1, t2) -> Both (untyped t1, untyped t2)
  | Either (t1, t2) -> Either (untyped t1, untyped t2)
  | Move_down (t, key, _) -> Move_down (untyped t, key)
  | Move_up _ -> Move_up
  | Any_or_all (t's, Unit) -> Any (List.map t's ~f:untyped)
  | Nothing -> Nothing
  | Unit -> Unit_dictionary
  | Stable (m, used_at) ->
    let (module M) = One_format.unwrap m in
    Atom ([], Type_constructor_digest.of_binable (module M) used_at)
  | Stable1 (t, _, type_constructor_digest) ->
    Atom ([ untyped t ], type_constructor_digest)
  | Stable2 (t1, t2, _, type_constructor_digest) ->
    Atom ([ untyped t1; untyped t2 ], type_constructor_digest)
  | Stable3 (t1, t2, t3, _, type_constructor_digest) ->
    Atom ([ untyped t1; untyped t2; untyped t3 ], type_constructor_digest)
  | Return _ -> Return
  (* [Return] is semantically the same as [Return_immutable] from the perspective of the
     trace-types check.
  *)
  | Return_immutable _ -> Return
  | Map (t, _) -> Map (untyped t)
  | With_loc_for_one_sided (t, loc) -> With_loc_for_one_sided (untyped t, loc)
  | Disallow_unused_fields t -> Disallow_unused_fields (untyped t)
;;

module Private = struct
  let run = run
end
