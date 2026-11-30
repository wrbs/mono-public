open! Base
open! Import
include Attrs_intf

let make_option context =
  Attribute.declare "trace_types.option" context Ast_pattern.(pstr nil) ()
;;

let for_declaration (type target) (context : target Attribute.Context.t) =
  let module M = struct
    type nonrec target = target

    let name =
      Attribute.declare
        "trace_types.name"
        context
        Ast_pattern.(pstr (pstr_eval (estring __) nil ^:: nil))
        (fun x -> x)
    ;;

    let id =
      Attribute.declare
        "trace_types.id"
        context
        Ast_pattern.(pstr (pstr_eval (eint __) nil ^:: nil))
        (fun x -> x)
    ;;

    let sort_key =
      Attribute.declare
        "trace_types.sort_key"
        context
        Ast_pattern.(pstr (pstr_eval __ nil ^:: nil))
        (fun x -> x)
    ;;

    let drop_default_serializer =
      Attribute.declare
        "trace_types.drop_default_serializer"
        context
        Ast_pattern.(pstr nil)
        ()
    ;;

    let extra_serializer =
      Attribute.declare
        "trace_types.serializer"
        context
        Ast_pattern.(pstr (pstr_eval __ nil ^:: nil))
        (fun x -> x)
    ;;

    let drop_default_deserializer =
      Attribute.declare
        "trace_types.drop_default_deserializer"
        context
        Ast_pattern.(pstr nil)
        ()
    ;;

    let extra_deserializer =
      Attribute.declare
        "trace_types.deserializer"
        context
        Ast_pattern.(pstr (pstr_eval __ nil ^:: nil))
        (fun x -> x)
    ;;

    let default_value =
      Attribute.declare
        "trace_types.default"
        context
        Ast_pattern.(pstr (pstr_eval __ nil ^:: nil))
        (fun x -> x)
    ;;

    let option = make_option context
  end
  in
  (module M : For_declaration with type target = target)
;;

module For_label_declaration = (val for_declaration Attribute.Context.label_declaration)

module For_constructor_declaration =
  (val for_declaration Attribute.Context.constructor_declaration)

module For_row_field = (val for_declaration Attribute.Context.rtag)

module For_type = struct
  let context = Attribute.Context.core_type
  let stable = Attribute.declare "trace_types.stable" context Ast_pattern.(pstr nil) ()

  let stable_constructor =
    Attribute.declare "trace_types.stable_constructor" context Ast_pattern.(pstr nil) ()
  ;;

  let option = make_option context
end
