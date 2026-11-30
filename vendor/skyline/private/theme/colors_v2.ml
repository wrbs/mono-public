open! Core
open! Js_of_ocaml

let set_css_property name value =
  Dom_html.document##.documentElement##.style##setProperty
    (Js.string name)
    (Js.string value)
    Js.undefined
  |> (ignore : _ Js.t -> unit)
;;

let remove_css_property name =
  Dom_html.document##.documentElement##.style##removeProperty (Js.string name)
  |> (ignore : _ Js.t -> unit)
;;

let install palettes =
  Skyline_tokens_v2.Colors.Semantic_palettes.Private.to_css_vars palettes
  |> List.iter ~f:(fun (name, value) ->
    set_css_property name (Css_data_type.Color.to_string_css value))
;;

let clear () =
  List.iter
    Skyline_tokens_v2.Colors.Semantic_palettes.Private.all_css_var_names
    ~f:remove_css_property
;;
