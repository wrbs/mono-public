open! Base
open! Import

type t =
  | Serializer
  | Deserializer

let base_value_name = function
  | Serializer -> "serializer"
  | Deserializer -> "deserializer"
;;

let canonical_name t ~type_name =
  if String.( = ) type_name "t"
  then base_value_name t
  else type_name ^ "_" ^ base_value_name t
;;

let canonical_name_def t ~type_name ~loc = pvar (canonical_name t ~type_name) ~loc

let canonical_name_use t ~type_name:{ txt = lident; loc } ~mode =
  let lident =
    match lident with
    | Lident type_name -> Lident (canonical_name t ~type_name)
    | Ldot (lident, type_name) -> Ldot (lident, canonical_name t ~type_name)
    | Lapply _ -> Utils.unsupported "Lapply" ~loc
  in
  pexp_ident ~loc { txt = lident; loc } |> Mode_attr.wrap mode
;;

let canonical_name_sig t td ~portable =
  let loc = td.ptype_loc in
  let td = name_type_params_in_td td in
  let type_ ~make_arrow =
    let to_type core_type =
      let loc = core_type.ptyp_loc in
      match t with
      | Serializer -> [%type: [%t core_type] Ppx_trace_types_runtime.Serializer.t]
      | Deserializer -> [%type: [%t core_type] Ppx_trace_types_runtime.Deserializer.t]
    in
    List.fold_right
      td.ptype_params
      ~init:(to_type (core_type_of_type_declaration td))
      ~f:(fun (tp, _variance) acc -> make_arrow (to_type tp) acc)
  in
  let make_vd ~make_arrow ~modalities =
    Ppxlib_jane.Ast_builder.Default.value_description
      ~loc
      ~name:(Located.mk ~loc (canonical_name t ~type_name:td.ptype_name.txt))
      ~type_:(type_ ~make_arrow)
      ~prim:[]
      ~modalities
  in
  if List.is_empty td.ptype_params || not portable
  then
    make_vd
      ~make_arrow:(fun arg ret -> [%type: [%t arg] -> [%t ret]])
      ~modalities:(if portable then Ppxlib_jane.Shim.Modalities.portable ~loc else [])
    |> psig_value ~loc
  else (
    let vd =
      make_vd
        ~make_arrow:(fun arg ret -> [%type: [%t arg] @ p -> [%t ret] @ p])
        ~modalities:(Ppxlib_jane.Shim.Modalities.portable ~loc)
    in
    let vd =
      { vd with
        pval_attributes =
          [ { attr_name = Loc.make ~loc "mode"
            ; attr_payload = PStr [%str p = (portable, nonportable)]
            ; attr_loc = loc
            }
          ]
      }
    in
    [%sigi: [%%template: [%%i psig_value ~loc vd]]])
;;

let stable t ~loc ~mode =
  let f =
    match t with
    | Serializer -> [%expr Ppx_trace_types_runtime.Serializer.stable]
    | Deserializer -> [%expr Ppx_trace_types_runtime.Deserializer.stable]
  in
  Mode_attr.wrap mode f
;;

let modeify_module_name name ~portable ~loc =
  let mode = if portable then Mode_attr.of_string "portable" else Mode_attr.empty in
  let module_name = pmod_ident ~loc (Loc.make ~loc (Longident.parse name)) in
  Mode_attr.wrap_module mode module_name
;;

let name_dot_make ~name ~mode ~loc =
  pexp_ident ~loc (Loc.make ~loc (Ldot (Lident name, "make"))) |> Mode_attr.wrap mode
;;

let append_fresh_module_name preamble ~to_ ~loc =
  let name = gen_symbol ~prefix:to_ () in
  let preamble =
    preamble
    @ [ pstr_module
          ~loc
          (module_binding
             ~loc
             ~name:(Loc.make ~loc (Some name))
             ~expr:(pmod_ident ~loc (Loc.make ~loc (Lident to_))))
      ]
  in
  preamble, name
;;

let stable_with_one_parameter t ~tick_a_type ~loc ~mode ~portable =
  match t with
  | Serializer ->
    let preamble, name =
      append_fresh_module_name
        ~loc
        ~to_:"Stable_with_one_parameter"
        [%str
          open struct
            module M = struct
              type nonrec 'a t = [%t tick_a_type] [@@deriving bin_io, sexp]
            end

            module Stable_with_one_parameter =
              [%m
                modeify_module_name
                  "Ppx_trace_types_runtime.Serializer.Stable_with_one_parameter"
                  ~portable
                  ~loc]
                (M)
          end]
    in
    name_dot_make ~mode ~name ~loc, ~preamble
  | Deserializer ->
    let preamble, name =
      append_fresh_module_name
        ~loc
        ~to_:"Stable_with_one_parameter"
        [%str
          open struct
            module M = struct
              type nonrec 'a t = [%t tick_a_type] [@@deriving bin_io, sexp]
            end

            module Stable_with_one_parameter =
              [%m
                modeify_module_name
                  "Ppx_trace_types_runtime.Deserializer.Stable_with_one_parameter"
                  ~portable
                  ~loc]
                (M)
          end]
    in
    name_dot_make ~mode ~name ~loc, ~preamble
;;

let stable_with_two_parameters t ~tick_a_tick_b_type ~loc ~mode ~portable =
  match t with
  | Serializer ->
    let preamble, name =
      append_fresh_module_name
        ~loc
        ~to_:"Stable_with_two_parameters"
        [%str
          open struct
            module M = struct
              type nonrec ('a, 'b) t = [%t tick_a_tick_b_type] [@@deriving bin_io, sexp]
            end

            module Stable_with_two_parameters =
              [%m
                modeify_module_name
                  "Ppx_trace_types_runtime.Serializer.Stable_with_two_parameters"
                  ~portable
                  ~loc]
                (M)
          end]
    in
    name_dot_make ~mode ~name ~loc, ~preamble
  | Deserializer ->
    let preamble, name =
      append_fresh_module_name
        ~loc
        ~to_:"Stable_with_two_parameters"
        [%str
          open struct
            module M = struct
              type nonrec ('a, 'b) t = [%t tick_a_tick_b_type] [@@deriving bin_io, sexp]
            end

            module Stable_with_two_parameters =
              [%m
                modeify_module_name
                  "Ppx_trace_types_runtime.Deserializer.Stable_with_two_parameters"
                  ~portable
                  ~loc]
                (M)
          end]
    in
    name_dot_make ~mode ~name ~loc, ~preamble
;;

let stable_with_three_parameters t ~tick_a_tick_b_tick_c_type ~loc ~mode ~portable =
  match t with
  | Serializer ->
    let preamble, name =
      append_fresh_module_name
        ~loc
        ~to_:"Stable_with_three_parameters"
        [%str
          open struct
            module M = struct
              type nonrec ('a, 'b, 'c) t = [%t tick_a_tick_b_tick_c_type]
              [@@deriving bin_io, sexp]
            end

            module Stable_with_three_parameters =
              [%m
                modeify_module_name
                  "Ppx_trace_types_runtime.Serializer.Stable_with_three_parameters"
                  ~portable
                  ~loc]
                (M)
          end]
    in
    name_dot_make ~mode ~name ~loc, ~preamble
  | Deserializer ->
    let preamble, name =
      append_fresh_module_name
        ~loc
        ~to_:"Stable_with_three_parameters"
        [%str
          open struct
            module M = struct
              type nonrec ('a, 'b, 'c) t = [%t tick_a_tick_b_tick_c_type]
              [@@deriving bin_io, sexp]
            end

            module Stable_with_three_parameters =
              [%m
                modeify_module_name
                  "Ppx_trace_types_runtime.Deserializer.Stable_with_three_parameters"
                  ~portable
                  ~loc]
                (M)
          end]
    in
    name_dot_make ~mode ~name ~loc, ~preamble
;;
