open! Base
open! Ppxlib

let located (ir : _ Ir.t) ~loc = { txt = ir; loc }

let rec of_type ({ ptyp_desc; ptyp_loc = loc; _ } as type_) ~custom =
  match custom type_ with
  | Some custom -> Custom custom |> located ~loc
  | None ->
    (match ptyp_desc with
     | Ptyp_constr (longident, args) ->
       let type_ir =
         (match Unstring_attrs.Format_attr.get Unstring_attrs.stringable type_ with
          | None ->
            Type
              { name = longident.txt
              ; attrs =
                  { none = Unstring_attrs.Format_attr.get Unstring_attrs.none type_
                  ; repeated = Attribute.get Unstring_attrs.repeated type_
                  ; pattern = Unstring_attrs.Format_attr.get Unstring_attrs.pattern type_
                  ; unit = Unstring_attrs.Format_attr.get Unstring_attrs.unit type_
                  ; char = Attribute.get Unstring_attrs.char type_
                  }
              ; args = List.map args ~f:(of_type ~custom)
              }
          | Some pattern -> Stringable { name = longident.txt; pattern })
         |> located ~loc
       in
       (match Unstring_attrs.Format_attr.get Unstring_attrs.format_type type_ with
        | None -> type_ir
        | Some format ->
          Format
            { fields = [ Number 1, type_ir ]
            ; format
            ; wrapper = { join_method = `Tuple; constructor = `None }
            }
          |> located ~loc)
     | Ptyp_variant (rows, Closed, _) ->
       let rows = List.map rows ~f:(of_variant_row ~custom) in
       Variant rows |> located ~loc
     | Ptyp_var (name, _) -> Type_var name |> located ~loc
     | Ptyp_tuple elements ->
       let format =
         match Unstring_attrs.Format_attr.get Unstring_attrs.format_type type_ with
         | Some format -> format
         | None -> Location.raise_errorf ~loc "[@format] is required for tuple types"
       in
       let fields = of_tuple elements ~custom in
       Format { fields; format; wrapper = { join_method = `Tuple; constructor = `None } }
       |> located ~loc
     | _ -> Location.raise_errorf ~loc "Unsupported type for [%%unstring: ...]")

and of_tuple tuple_elements ~custom =
  List.folding_map tuple_elements ~init:0 ~f:(fun numbered_count (label, type_) ->
    match label with
    | None ->
      let n = numbered_count + 1 in
      n, (Ir.Hole_key.Number n, of_type type_ ~custom)
    | Some label -> numbered_count, (Ir.Hole_key.Label label, of_type type_ ~custom))

and of_variant_row ({ prf_desc; prf_loc = loc; _ } as row) ~custom =
  match prf_desc with
  | Rtag ({ txt = tag; loc }, accepts_no_argument, possible_types) ->
    (match accepts_no_argument, possible_types with
     | _, [] ->
       assert accepts_no_argument;
       let format =
         match Unstring_attrs.Format_attr.get Unstring_attrs.format_rtag row with
         | Some format -> format
         | None -> Location.raise_errorf ~loc "[@format] is required for each variant"
       in
       Format
         { fields = []
         ; format
         ; wrapper = { join_method = `Tuple; constructor = `Poly_variant tag }
         }
       |> located ~loc
     | false, [ arg ] ->
       Format
         { fields = [ Number 1, of_type arg ~custom ]
         ; format = { txt = [ Hole (Number 1) ]; loc }
         ; wrapper = { join_method = `Tuple; constructor = `Poly_variant tag }
         }
       |> located ~loc
     | _ ->
       Location.raise_errorf
         ~loc:row.prf_loc
         "ppx_unstring: polymorphic variants with more than one argument type (the `&` \
          syntax) are not supported.")
  | Rinherit type_ -> Inherit { type_; value = of_type type_ ~custom } |> located ~loc
;;

let of_expression ({ pexp_desc; pexp_loc = loc; _ } as expression) ~custom =
  let expression, type_ =
    match pexp_desc with
    | Pexp_constraint (expression, Some type_, _) -> expression, Some type_
    | _ -> expression, None
  in
  let format =
    Ast_pattern.parse
      (Format_expression.ast_pattern ~default:`Plain ())
      expression.pexp_loc
      expression
      Format_expression.parse
  in
  let fields =
    match type_ with
    | Some { ptyp_desc = Ptyp_tuple elements; _ } -> of_tuple elements ~custom
    | Some ({ ptyp_desc = _; _ } as type_) -> of_tuple [ None, type_ ] ~custom
    | None -> []
  in
  Format { fields; format; wrapper = { join_method = `Tuple; constructor = `None } }
  |> located ~loc
;;

let of_decl ({ ptype_kind; ptype_params; ptype_loc = loc; _ } as type_decl) ~custom =
  let type_vars =
    List.filter_map ptype_params ~f:(function
      | { ptyp_desc = Ptyp_var (name, _); _ }, _ -> Some name
      | _ -> None)
  in
  let body =
    match ptype_kind with
    | Ptype_record fields ->
      let format =
        match
          Unstring_attrs.Format_attr.get Unstring_attrs.format_type_decl type_decl
        with
        | Some format -> format
        | None -> Location.raise_errorf ~loc "Record types require [@@@@format \"...\"]"
      in
      let fields =
        List.map fields ~f:(fun { pld_name; pld_type; _ } ->
          Ir.Hole_key.Label pld_name.txt, of_type pld_type ~custom)
      in
      Format { fields; format; wrapper = { join_method = `Record; constructor = `None } }
      |> located ~loc
    | Ptype_variant constructors ->
      let variants =
        constructors
        |> List.map ~f:(fun ({ pcd_name; pcd_args; pcd_loc = loc; _ } as constructor) ->
          let format =
            match Unstring_attrs.Format_attr.get Unstring_attrs.format constructor with
            | Some format -> format
            | None ->
              Location.raise_errorf
                ~loc
                "Missing [@format \"...\"] attribute on constructor %s"
                pcd_name.txt
          in
          let constructor = `Variant pcd_name.txt in
          match pcd_args with
          | Pcstr_tuple types ->
            let fields =
              List.map types ~f:(fun { pca_type; _ } -> None, pca_type)
              |> of_tuple ~custom
            in
            Format { fields; format; wrapper = { join_method = `Tuple; constructor } }
            |> located ~loc
          | Pcstr_record record_fields ->
            let fields =
              List.map record_fields ~f:(fun { pld_name; pld_type; _ } ->
                Ir.Hole_key.Label pld_name.txt, of_type pld_type ~custom)
            in
            Format { fields; format; wrapper = { join_method = `Record; constructor } }
            |> located ~loc)
      in
      Variant variants |> located ~loc
    | Ptype_abstract ->
      let manifest =
        match type_decl.ptype_manifest with
        | Some manifest -> manifest
        | None ->
          Location.raise_errorf
            ~loc
            "Abstract types without manifest cannot derive unstring"
      in
      of_type manifest ~custom
    | Ptype_open -> Location.raise_errorf ~loc "Open types are not supported"
    | Ptype_record_unboxed_product _ ->
      Location.raise_errorf ~loc "Unboxed record types are not supported"
  in
  body, ~type_vars
;;
