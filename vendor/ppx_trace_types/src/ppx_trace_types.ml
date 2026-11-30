open! Base
open! Import

module For_testing = struct
  module Utils = Utils
end

let generate
  ~loc:_
  ~path:_
  (_rec_flag, tds)
  ~which_conversion
  ~use_compact_default_id_generation
  ~portable
  =
  List.concat_map tds ~f:(fun td ->
    let loc = td.ptype_loc in
    let bound_modes, mode, ~extra_ignores =
      match portable with
      | false -> [%expr p = nonportable], Mode_attr.empty, ~extra_ignores:[%str]
      | true ->
        (match td.ptype_params with
         | [] ->
           [%expr p = nonportable], Mode_attr.of_string "portable", ~extra_ignores:[%str]
         | _ :: _ ->
           let bound_modes = [%expr p = (portable, nonportable)] in
           let mode = Mode_attr.of_string "p" in
           let extra_ignores =
             [%str
               let%template _ =
                 [%e
                   Which_conversion.canonical_name_use
                     which_conversion
                     ~mode
                     ~type_name:(Loc.make ~loc (Lident td.ptype_name.txt))]
               [@@mode [%e bound_modes]]
               ;;]
           in
           bound_modes, mode, ~extra_ignores)
    in
    let conversion, ~preamble =
      Type.conversion
        (Type.of_type_decl
           td
           ~mode
           ~portable
           ~default_id_generation:
             (match use_compact_default_id_generation with
              | true -> Compact
              | false -> Hash))
        ~which_conversion
    in
    [%str
      (* Here, we open the preamble outside of the conversion function so that the
         conversion function can be portable. This is the whole point of having
         accumulated the preamble: we don't want to define it in the conversion function
         itself, because the preamble can include functor applications, and the
         type-system doesn't currently know when functor applications are allowed to be
         portable.
      *)
      [%%i
        pstr_open
          ~loc
          (open_infos ~loc ~expr:(pmod_structure ~loc preamble) ~override:Fresh)]

      let%template [%p
                     Which_conversion.canonical_name_def
                       which_conversion
                       ~type_name:td.ptype_name.txt
                       ~loc]
        =
        [%e conversion]
      [@@mode [%e bound_modes]]
      ;;]
    @ extra_ignores)
;;

let generate_serializers ~loc ~path tds use_compact_default_id_generation portable =
  generate
    ~loc
    ~path
    tds
    ~which_conversion:Serializer
    ~use_compact_default_id_generation
    ~portable
;;

let generate_deserializers ~loc ~path tds use_compact_default_id_generation portable =
  generate
    ~loc
    ~path
    tds
    ~which_conversion:Deserializer
    ~use_compact_default_id_generation
    ~portable
;;

let generate_conversions ~loc ~path tds use_compact_default_id_generation portable =
  generate_serializers ~loc ~path tds use_compact_default_id_generation portable
  @ generate_deserializers ~loc ~path tds use_compact_default_id_generation portable
;;

let generate_sigs
  ~loc:_
  ~path:_
  (_rec_flag, tds)
  ~(which_conversion : Which_conversion.t)
  ~portable
  =
  List.map tds ~f:(fun td ->
    Which_conversion.canonical_name_sig which_conversion td ~portable)
;;

let generate_serializer_sigs ~loc ~path tds portable =
  generate_sigs ~loc ~path tds ~which_conversion:Serializer ~portable
;;

let generate_deserializer_sigs ~loc ~path tds portable =
  generate_sigs ~loc ~path tds ~which_conversion:Deserializer ~portable
;;

let generate_conversions_sigs ~loc ~path tds portable =
  generate_serializer_sigs ~loc ~path tds portable
  @ generate_deserializer_sigs ~loc ~path tds portable
;;

let use_compact_default_id_generation_arg =
  Deriving.Args.flag "use_compact_default_id_generation"
;;

let portable_arg = Deriving.Args.flag "portable"

(* There are two ways to access the portable version of trace_types

   [@@deriving trace_types ~portable] [@@deriving trace_types [@modality portable]]

   The first is recommended where it can be used because it's syntactically simpler and
   similar to other ppxes. The second interacts better with ppx_template, e.g. you can
   template a signature over whether the trace_types are portable. *)
let add_deriving_with_explicit_portable_option name ~str_type_decl ~sig_type_decl =
  let str_type_decl ~portable =
    Deriving.Generator.make
      Deriving.Args.(empty +> use_compact_default_id_generation_arg +> portable_arg)
      (fun ~loc ~path (rec_, tds) use_compact_default_id_generation_arg portable' ->
        str_type_decl
          ~loc
          ~path
          (rec_, tds)
          use_compact_default_id_generation_arg
          (portable || portable')
        |> Ppxlib_jane.suppress_imprecise_kind_annotation_warning_in_structure ~loc tds)
  in
  let sig_type_decl ~portable =
    Deriving.Generator.make
      Deriving.Args.(empty +> portable_arg)
      (fun ~loc ~path (rec_, tds) portable' ->
        sig_type_decl ~loc ~path (rec_, tds) (portable || portable')
        |> Ppxlib_jane.suppress_imprecise_kind_annotation_warning_in_signature ~loc tds)
  in
  ignore
    (Deriving.add
       name
       ~str_type_decl:(str_type_decl ~portable:false)
       ~sig_type_decl:(sig_type_decl ~portable:false)
     : Deriving.t);
  ignore
    (Deriving.add
       (name ^ "__portable")
       ~str_type_decl:(str_type_decl ~portable:true)
       ~sig_type_decl:(sig_type_decl ~portable:true)
     : Deriving.t)
;;

let () =
  add_deriving_with_explicit_portable_option
    "serializer"
    ~str_type_decl:generate_serializers
    ~sig_type_decl:generate_serializer_sigs
;;

let () =
  add_deriving_with_explicit_portable_option
    "deserializer"
    ~str_type_decl:generate_deserializers
    ~sig_type_decl:generate_deserializer_sigs
;;

let () =
  add_deriving_with_explicit_portable_option
    "trace_types"
    ~str_type_decl:generate_conversions
    ~sig_type_decl:generate_conversions_sigs
;;
