open Base
open! Ppxlib
open Ast_builder.Default

(* Pattern that matches either a type payload or an expression payload. *)
let unstring_payload =
  let open Ast_pattern in
  map (ptyp __) ~f:(fun f ctyp -> f (`Type ctyp))
  ||| map (pstr (pstr_eval __ nil ^:: nil)) ~f:(fun f expr -> f (`Expr expr))
;;

let ir_of_payload ~custom = function
  | `Type type_ -> Ast_parse.of_type type_ ~custom:(Attribute.get custom)
  | `Expr expression -> Ast_parse.of_expression expression ~custom:(Attribute.get custom)
;;

let unstring_unified =
  Extension.declare
    "ppx_unstring.unstring"
    Extension.Context.expression
    unstring_payload
    (fun ~loc:_ ~path:_ payload ->
       ir_of_payload payload ~custom:Unstring_attrs.custom_unstring_core_type
       |> Codegen.Unstring.of_ir ~type_params:(Map.empty (module String))
       |> Merlin_helpers.hide_expression)
;;

let unstring_with_restring =
  Extension.declare
    "ppx_unstring.unstring.with_restring"
    Extension.Context.expression
    unstring_payload
    (fun ~loc ~path:_ payload ->
       [%expr
         [%e
           ir_of_payload payload ~custom:Unstring_attrs.custom_unstring_core_type
           |> Codegen.Unstring.of_ir ~type_params:(Map.empty (module String))]
         , [%e
             ir_of_payload payload ~custom:Unstring_attrs.custom_restring_core_type
             |> Codegen.Restring.of_ir ~type_params:(Map.empty (module String))]]
       |> Merlin_helpers.hide_expression)
;;

(* Corrections are suggested source edits, not AST rewrites. This lint traversal inspects
   the original AST and registers a replacement location and text with the PPX driver. The
   driver writes the resulting source to a [.ppx-corrected] file, which the build system
   presents as a diff that the user can choose to accept. *)
let format_attr_corrections =
  object
    inherit Ast_traverse.iter as super

    method! constructor_declaration declaration =
      Unstring_attrs.Format_attr.register_shorthand_corrections
        Unstring_attrs.format
        declaration.pcd_attributes;
      super#constructor_declaration declaration

    method! row_field field =
      Unstring_attrs.Format_attr.register_shorthand_corrections
        Unstring_attrs.format_rtag
        field.prf_attributes;
      super#row_field field

    method! core_type type_ =
      List.iter
        [ Unstring_attrs.format_type
        ; Unstring_attrs.none
        ; Unstring_attrs.pattern
        ; Unstring_attrs.stringable
        ; Unstring_attrs.unit
        ]
        ~f:(fun attribute ->
          Unstring_attrs.Format_attr.register_shorthand_corrections
            attribute
            type_.ptyp_attributes);
      super#core_type type_

    method! type_declaration declaration =
      Unstring_attrs.Format_attr.register_shorthand_corrections
        Unstring_attrs.format_type_decl
        declaration.ptype_attributes;
      super#type_declaration declaration
  end
;;

let lint_impl structure =
  format_attr_corrections#structure structure;
  []
;;

let lint_intf signature =
  format_attr_corrections#signature signature;
  []
;;

let () =
  Ppxlib.Driver.register_transformation
    "ppx_unstring"
    ~extensions:[ unstring_unified; unstring_with_restring ]
    ~lint_impl
    ~lint_intf
;;

module Deriver = struct
  let of_string_name_of_type_name type_name =
    if String.equal type_name "t" then "of_string" else type_name ^ "_of_string"
  ;;

  module On_ambiguity = struct
    type t =
      | Raise
      | Raise_opaque
      | Pick_first

    let of_expression_exn (expr : expression) =
      match expr.pexp_desc with
      | Pexp_variant ("Raise", None) -> Raise
      | Pexp_variant ("Pick_first", None) -> Pick_first
      | Pexp_variant ("Raise_opaque", None) -> Raise_opaque
      | _ ->
        Location.raise_errorf
          ~loc:expr.pexp_loc
          "Expected `Raise, `Pick_first, or `Raise_opaque"
    ;;
  end

  let generate_of_string_binding ~loc ~type_decl ~on_ambiguity =
    (match type_decl.ptype_params with
     | _ :: _ ->
       Location.raise_errorf ~loc "~of_string is not supported for parameterized types"
     | [] -> ());
    let type_name = type_decl.ptype_name.txt in
    let binding_name = of_string_name_of_type_name type_name in
    let on_ambiguity_expr =
      match on_ambiguity with
      | On_ambiguity.Raise ->
        let result_type = ptyp_constr ~loc { txt = Lident type_name; loc } [] in
        let sexp_of_expr =
          pexp_extension ~loc ({ txt = "sexp_of"; loc }, PTyp result_type)
        in
        [%expr `Raise [%e sexp_of_expr]]
      | Raise_opaque -> [%expr `Raise (fun _ -> Unstring.For_ppx.Sexp.Atom "<opaque>")]
      | Pick_first -> [%expr `Pick_first]
    in
    let of_string_expr =
      [%expr
        Unstring.For_ppx.Staged.unstage
          (Unstring.make_of_string
             [%e evar ~loc (Codegen.Unstring.binding_name type_name)]
             ~compile_when:`Lazily
             ~on_ambiguity:[%e on_ambiguity_expr])]
    in
    pstr_value
      ~loc
      Nonrecursive
      [ value_binding ~loc ~pat:(pvar ~loc binding_name) ~expr:of_string_expr ]
  ;;

  let generate_unstring ~loc ~type_decl ~of_string ~on_ambiguity ~restring =
    let deriver ~binding_name ~custom ~of_ir =
      let ir, ~type_vars = Ast_parse.of_decl type_decl ~custom:(Attribute.get custom) in
      let type_params =
        List.map type_vars ~f:(fun type_var -> type_var, "__param_" ^ type_var)
        |> Map.of_alist_exn (module String)
      in
      let param_names = List.map type_vars ~f:(Map.find_exn type_params) in
      let unwrapped_expr = of_ir ~type_params ir in
      let expr =
        List.fold_right param_names ~init:unwrapped_expr ~f:(fun param_name body ->
          [%expr fun [%p pvar ~loc param_name] -> [%e body]])
      in
      let name = binding_name type_decl.ptype_name.txt in
      [%stri let [%p pvar ~loc name] = [%e expr]]
    in
    let unstring_items =
      [ deriver
          ~binding_name:Codegen.Unstring.binding_name
          ~custom:Unstring_attrs.custom_unstring_core_type
          ~of_ir:Codegen.Unstring.of_ir
      ]
    in
    let of_string_items =
      match of_string, on_ambiguity with
      | false, None -> []
      | false, Some _ -> Location.raise_errorf ~loc "~on_ambiguity requires ~of_string"
      | true, None -> Location.raise_errorf ~loc "~of_string requires ~on_ambiguity"
      | true, Some on_ambiguity_expr ->
        let on_ambiguity = On_ambiguity.of_expression_exn on_ambiguity_expr in
        [ generate_of_string_binding ~loc ~type_decl ~on_ambiguity ]
    in
    let restring_items =
      match restring with
      | false -> []
      | true ->
        [ deriver
            ~binding_name:Codegen.Restring.binding_name
            ~custom:Unstring_attrs.custom_restring_core_type
            ~of_ir:Codegen.Restring.of_ir
        ]
    in
    unstring_items @ of_string_items @ restring_items
  ;;

  let generator =
    Deriving.Generator.V2.make
      Deriving.Args.(
        empty +> flag "of_string" +> arg "on_ambiguity" __ +> flag "restring")
      (fun ~ctxt (_, type_decls) of_string on_ambiguity restring ->
        let loc = Expansion_context.Deriver.derived_item_loc ctxt in
        match type_decls with
        | [ type_decl ] ->
          generate_unstring ~loc ~type_decl ~of_string ~on_ambiguity ~restring
        | _ -> Location.raise_errorf ~loc "unstring deriving expects exactly one type")
  ;;
end

module Signature = struct
  let result_type_of_type_decl ~loc type_decl =
    let type_name = type_decl.ptype_name.txt in
    let params = List.map type_decl.ptype_params ~f:(fun (core_type, _) -> core_type) in
    ptyp_constr ~loc { txt = Lident type_name; loc } params
  ;;

  let generate_of_string_sig_item ~loc ~type_decl =
    let binding_name = Deriver.of_string_name_of_type_name type_decl.ptype_name.txt in
    let result_type = result_type_of_type_decl ~loc type_decl in
    let staged_fn_type = [%type: string -> [%t result_type]] in
    psig_value
      ~loc
      (value_description
         ~loc
         ~name:{ txt = binding_name; loc }
         ~type_:staged_fn_type
         ~prim:[])
  ;;

  let generate_sig ~loc ~type_decl ~of_string ~restring =
    let sig_item ~binding_name ~expected_type =
      let type_name = type_decl.ptype_name.txt in
      let params = List.map type_decl.ptype_params ~f:(fun (core_type, _) -> core_type) in
      let result_type = ptyp_constr ~loc { txt = Lident type_name; loc } params in
      let full_type =
        List.fold_right params ~init:(expected_type ~loc result_type) ~f:(fun param acc ->
          match param.ptyp_desc with
          | Ptyp_var (name, _) ->
            [%type: [%t expected_type ~loc (ptyp_var ~loc name)] -> [%t acc]]
          | _ -> acc)
      in
      psig_value
        ~loc
        (value_description
           ~loc
           ~name:{ txt = binding_name type_name; loc }
           ~type_:full_type
           ~prim:[])
    in
    let unstring_item =
      sig_item
        ~binding_name:Codegen.Unstring.binding_name
        ~expected_type:(fun ~loc param -> [%type: [%t param] Unstring.t])
    in
    let of_string_items =
      if of_string then [ generate_of_string_sig_item ~loc ~type_decl ] else []
    in
    let restring_items =
      if restring
      then
        [ sig_item
            ~binding_name:Codegen.Restring.binding_name
            ~expected_type:(fun ~loc param -> [%type: [%t param] -> string])
        ]
      else []
    in
    [ unstring_item ] @ of_string_items @ restring_items
  ;;

  let generator =
    Deriving.Generator.V2.make
      Deriving.Args.(empty +> flag "of_string" +> flag "restring")
      (fun ~ctxt (_, type_decls) of_string restring ->
        let loc = Expansion_context.Deriver.derived_item_loc ctxt in
        match type_decls with
        | [ type_decl ] -> generate_sig ~loc ~type_decl ~of_string ~restring
        | _ -> Location.raise_errorf ~loc "unstring deriving expects exactly one type")
  ;;
end

let () =
  Deriving.add
    "unstring"
    ~str_type_decl:Deriver.generator
    ~sig_type_decl:Signature.generator
  |> Deriving.ignore
;;
