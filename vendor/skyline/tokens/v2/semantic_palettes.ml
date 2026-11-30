open! Core

module Intent = struct
  type t = [ `Primary ] [@@deriving sexp_of, enumerate, equal]

  let to_string = function
    | `Primary -> "primary"
  ;;

  (* Type-level assertion that [t] is a subset of [Skyline_intent.t]. Stripped out in
     optimized builds *)
  let _to_skyline_intent (t : t) = (t :> Skyline_intent.t)
end

(* [Css_data_type.Color.t] doesn't provide sexp or equality functions, so we derive them
   from the rendered CSS. *)
module Color = struct
  type t = Css_data_type.Color.t

  let sexp_of_t t = Sexp.Atom (Css_data_type.Color.to_string_css t)

  let equal t1 t2 =
    String.equal
      (Css_data_type.Color.to_string_css t1)
      (Css_data_type.Color.to_string_css t2)
  ;;
end

module Stops = struct
  type t =
    { _50 : Color.t
    ; _100 : Color.t
    ; _200 : Color.t
    ; _300 : Color.t
    ; _400 : Color.t
    ; _500 : Color.t
    ; _600 : Color.t
    ; _700 : Color.t
    ; _800 : Color.t
    ; _900 : Color.t
    ; _950 : Color.t
    }
  [@@deriving sexp_of, equal]

  let init (f : Tailwind_colors.Brightness.t -> Css_data_type.Color.t) : t =
    { _50 = f `_50
    ; _100 = f `_100
    ; _200 = f `_200
    ; _300 = f `_300
    ; _400 = f `_400
    ; _500 = f `_500
    ; _600 = f `_600
    ; _700 = f `_700
    ; _800 = f `_800
    ; _900 = f `_900
    ; _950 = f `_950
    }
  ;;

  let get t (brightness : Tailwind_colors.Brightness.t) : Css_data_type.Color.t =
    match brightness with
    | `_50 -> t._50
    | `_100 -> t._100
    | `_200 -> t._200
    | `_300 -> t._300
    | `_400 -> t._400
    | `_500 -> t._500
    | `_600 -> t._600
    | `_700 -> t._700
    | `_800 -> t._800
    | `_900 -> t._900
    | `_950 -> t._950
  ;;

  let of_hue hue =
    init (fun brightness ->
      Tailwind_colors.create hue brightness |> Tailwind_colors.to_css_data_type)
  ;;
end

let hash_suffix =
  let position = Source_code_position.to_string [%here] in
  String.prefix (Md5.to_hex (Md5.digest_string position)) 10
;;

let custom_property_name (intent : Intent.t) (brightness : Tailwind_colors.Brightness.t) =
  [%string
    "--color-skyline-%{intent#Intent}-%{brightness#Tailwind_colors.Brightness}_hash_%{hash_suffix}"]
;;

module For_tokens = struct
  (* Token definitions use CSS var-backed colors to allow for overrides, while providing
     fallbacks if a palette is not overridden. *)
  let references intent brightness ~default : Css_data_type.Color.With_var.t =
    Css_data_type.Var.create
      ~default
      (Css_data_type.Custom_property_name.create_exn
         (custom_property_name intent brightness))
  ;;

  let primary = references `Primary
end

type t = { primary : Stops.t option } [@@deriving sexp_of, equal]

let create ?primary () = { primary }

let override_stops t (intent : Intent.t) =
  match intent with
  | `Primary -> t.primary
;;

module Private = struct
  let to_css_vars t =
    List.concat_map Intent.all ~f:(fun intent ->
      match override_stops t intent with
      | None -> []
      | Some stops ->
        List.map Tailwind_colors.Brightness.all ~f:(fun brightness ->
          custom_property_name intent brightness, Stops.get stops brightness))
  ;;

  let all_css_var_names =
    List.concat_map Intent.all ~f:(fun intent ->
      List.map Tailwind_colors.Brightness.all ~f:(custom_property_name intent))
  ;;
end
