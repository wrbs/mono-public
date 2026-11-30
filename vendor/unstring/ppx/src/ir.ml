open! Base
open! Ppxlib

module Hole_key = struct
  type t =
    | Number of int
    | Label of string
  [@@deriving sexp_of, compare ~localize]

  include functor Comparator.Make

  let to_string = function
    | Number n -> Int.to_string n
    | Label s -> s
  ;;

  let to_string_hum t ~total_count =
    match t with
    | Number n -> if total_count = 1 then "_" else Int.to_string n
    | Label s -> s
  ;;

  let label = function
    | Number _ -> None
    | Label s -> Some s
  ;;
end

module Format = struct
  module Segment = struct
    type 'hole t =
      | Pattern of Unstring_from_re.Model.t
      | Hole of 'hole
      | Embed of expression
  end

  type 'hole t = 'hole Segment.t list loc

  let substitute ({ txt = segments; loc } : Hole_key.t t) ~fields =
    let field_map =
      match Map.of_alist (module Hole_key) fields with
      | `Ok field_map -> field_map
      | `Duplicate_key key ->
        Location.raise_errorf
          ~loc
          "The field %%{%s} was supplied more than once"
          (Hole_key.to_string key)
    in
    let hole_keys =
      List.filter_map segments ~f:(function
        | Segment.Pattern _ | Embed _ -> None
        | Hole key -> Some key)
    in
    let hole_key_set =
      match List.find_all_dups hole_keys ~compare:Hole_key.compare with
      | [] -> Set.of_list (module Hole_key) hole_keys
      | _ :: _ as dups ->
        let dups = List.map dups ~f:Hole_key.to_string |> String.concat ~sep:", " in
        Location.raise_errorf
          ~loc
          "The following holes have been specified more than once: %s."
          dups
    in
    Map.iter_keys field_map ~f:(fun key ->
      if not (Set.mem hole_key_set key)
      then
        Location.raise_errorf
          ~loc
          "The format expression is expected to contain the hole %%{%s} but no such hole \
           found"
          (Hole_key.to_string_hum key ~total_count:(Map.length field_map)));
    Set.iter hole_key_set ~f:(fun key ->
      if not (Map.mem field_map key)
      then
        Location.raise_errorf
          ~loc
          "The hole %%{%s} inside the format expression does not correspond to any field"
          (Hole_key.to_string_hum key ~total_count:(Set.length hole_key_set)));
    { txt =
        List.map segments ~f:(function
          | Pattern pattern -> Segment.Pattern pattern
          | Hole key -> Hole (Map.find_exn field_map key)
          | Embed expression -> Embed expression)
    ; loc
    }
  ;;
end

module Repeated = struct
  type t =
    { lower : int option
    ; upper : int option
    ; sep : Hole_key.t Format.t
    }
end

module Type_attrs = struct
  type t =
    { none : Hole_key.t Format.t option
    ; repeated : Repeated.t option
    ; pattern : Hole_key.t Format.t option
    ; unit : Hole_key.t Format.t option
    ; char : expression option
    }

  let empty = { none = None; repeated = None; pattern = None; unit = None; char = None }
end

module Wrapper = struct
  type t =
    { join_method : [ `Record | `Tuple ]
    ; constructor : [ `None | `Variant of string | `Poly_variant of string ]
    }
end

type 'a t =
  | Format of
      { fields : (Hole_key.t * 'a t loc) list
      ; format : Hole_key.t Format.t
      ; wrapper : Wrapper.t
      }
  | Variant of 'a t loc list
  | Type of
      { name : Longident.t
      ; attrs : Type_attrs.t
      ; args : 'a t loc list
      }
  | Stringable of
      { name : Longident.t
      ; pattern : Hole_key.t Format.t
      }
  | Type_var of string
  | Inherit of
      { type_ : core_type
      ; value : 'a t loc
      }
  | Custom of 'a
