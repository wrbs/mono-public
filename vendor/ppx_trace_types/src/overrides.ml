open! Base
open! Import

module type S = sig
  type t

  val create : extra_conversions:expression list -> drop_default_conversion:bool -> t

  val to_conversion
    :  t
    -> default_conversion:expression
    -> loc:location
    -> mode:Mode_attr.t
    -> expression
end

module T = struct
  type t =
    { extra_conversions : expression list
    ; drop_default_conversion : bool
    }

  let create ~extra_conversions ~drop_default_conversion =
    { extra_conversions; drop_default_conversion }
  ;;

  let make_to_conversion combine_expr : _ =
    fun { extra_conversions; drop_default_conversion } ~default_conversion ~loc ~mode ->
    let list =
      (if drop_default_conversion then [] else [ default_conversion ]) @ extra_conversions
    in
    match list with
    | [ x ] -> x
    | l -> [%expr [%e combine_expr ~loc ~mode] [%e elist l ~loc]]
  ;;
end

module Serializer = struct
  include T

  let to_conversion =
    let to_conversion =
      make_to_conversion (fun ~loc ~mode ->
        [%expr
          [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Serializer.all]]
            ~deserialization_requirement:At_least_one_must_be_deserialized
            ~deserialization_requirement_for_current_deserializers:
              (`Other All_must_be_deserialized)])
    in
    fun ({ extra_conversions; drop_default_conversion } as t) ~default_conversion ~loc ->
      let t =
        if drop_default_conversion
        then t
        else (
          match extra_conversions with
          | [] -> t
          | extra_conversions ->
            { extra_conversions =
                [ [%expr
                    Ppx_trace_types_runtime.Serializer.all
                      ~deserialization_requirement:All_must_be_deserialized
                      ~deserialization_requirement_for_current_deserializers:
                        (`Other No_requirement)
                      [%e elist extra_conversions ~loc]]
                ]
            ; drop_default_conversion
            })
      in
      to_conversion t ~default_conversion ~loc
  ;;
end

module Deserializer = struct
  include T

  let to_conversion =
    make_to_conversion (fun ~loc ~mode ->
      Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Deserializer.any])
  ;;
end

type t =
  { serializer : Serializer.t
  ; deserializer : Deserializer.t
  }

let create
  (type target)
  (module A : Attrs.For_declaration with type target = target)
  declaration
  ~loc
  ~mode
  =
  { serializer =
      { extra_conversions = Option.to_list (Attribute.get A.extra_serializer declaration)
      ; drop_default_conversion =
          Option.is_some (Attribute.get A.drop_default_serializer declaration)
      }
  ; deserializer =
      (let drop_default_conversion =
         Option.is_some (Attribute.get A.drop_default_deserializer declaration)
       in
       { extra_conversions =
           List.filter_opt
             [ Attribute.get A.extra_deserializer declaration
             ; Option.map (Attribute.get A.default_value declaration) ~f:(fun expr ->
                 if Option.is_some (Attribute.get A.option declaration)
                    && not drop_default_conversion
                 then
                   Utils.unsupported
                     ~loc
                     "@default has no effect when @option is applied to the same \
                      declaration";
                 [%expr
                   [%e Mode_attr.wrap mode [%expr Trace_types.Deserializer.return_thunk]]
                     (fun () -> [%e expr])])
             ]
       ; drop_default_conversion
       })
  }
;;
