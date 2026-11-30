open! Base
open! Ppxlib
open Ast_builder.Default

module Wrapper = struct
  include Ir.Wrapper

  let expression { join_method; constructor } ~loc fields =
    let tuple_expr () =
      match fields with
      | [] -> [%expr ()]
      | _ ->
        List.map fields ~f:(fun (key, expr) -> Ir.Hole_key.label key, expr)
        |> Ppxlib_jane.Ast_builder.Default.pexp_tuple ~loc
    in
    let record_expr () =
      let fields =
        List.map fields ~f:(fun (key, expr) ->
          match key with
          | Label label -> { loc = expr.pexp_loc; txt = Lident label }, expr
          | Number _ -> Location.raise_errorf ~loc "Record formats require labelled holes")
      in
      pexp_record ~loc fields None
    in
    match join_method, constructor with
    | `Tuple, `None -> tuple_expr ()
    | `Tuple, `Variant constructor ->
      (match fields with
       | [] -> pexp_construct ~loc { loc; txt = Lident constructor } None
       | _ -> pexp_construct ~loc { loc; txt = Lident constructor } (Some (tuple_expr ())))
    | `Tuple, `Poly_variant tag ->
      (match fields with
       | [] -> pexp_variant ~loc tag None
       | _ -> pexp_variant ~loc tag (Some (tuple_expr ())))
    | `Record, `None -> record_expr ()
    | `Record, `Variant constructor ->
      pexp_construct ~loc { loc; txt = Lident constructor } (Some (record_expr ()))
    | `Record, `Poly_variant _ ->
      Location.raise_errorf ~loc "Polymorphic variants cannot have record payloads"
  ;;

  let pattern { join_method; constructor } ~loc fields =
    let tuple_pattern () =
      match fields with
      | [] -> [%pat? ()]
      | _ ->
        Ppxlib_jane.Ast_builder.Default.ppat_tuple
          ~loc
          (List.map fields ~f:(fun (key, pattern) -> Ir.Hole_key.label key, pattern))
          Closed
    in
    let record_pattern () =
      let fields =
        List.map fields ~f:(fun (key, pattern) ->
          match key with
          | Ir.Hole_key.Label label -> { loc; txt = Lident label }, pattern
          | Number _ -> Location.raise_errorf ~loc "Record formats require labelled holes")
      in
      ppat_record ~loc fields Closed
    in
    match join_method, constructor with
    | `Tuple, `None -> tuple_pattern ()
    | `Tuple, `Variant constructor ->
      (match fields with
       | [] -> ppat_construct ~loc { loc; txt = Lident constructor } None
       | _ ->
         ppat_construct ~loc { loc; txt = Lident constructor } (Some (tuple_pattern ())))
    | `Tuple, `Poly_variant tag ->
      (match fields with
       | [] -> ppat_variant ~loc tag None
       | _ -> ppat_variant ~loc tag (Some (tuple_pattern ())))
    | `Record, `None -> record_pattern ()
    | `Record, `Variant constructor ->
      ppat_construct ~loc { loc; txt = Lident constructor } (Some (record_pattern ()))
    | `Record, `Poly_variant _ ->
      Location.raise_errorf ~loc "Polymorphic variants cannot have record payloads"
  ;;
end

(* A hint we attach when the type of the generated expression for a given type doesn't
   match, as it likely indicates missing attributes *)
let error_message_for_type = function
  | Some "option" ->
    {| Hint: option types require a [@none "..."] attribute to specify the format for the None case.|}
  | Some "list" ->
    {| Hint: list types require a [@repeated _ ~sep:"..."] attribute to specify repetition.|}
  | Some "unit" ->
    {| Hint: unit types require a [@unit "..."] attribute to specify the expected literal.|}
  | Some "string" ->
    {| Hint: string types require a [@pattern ...] attribute to specify the accepted input.|}
  | Some "char" ->
    {| Hint: char types require a [@char ...] attribute to specify the accepted characters.|}
  | _ ->
    {| Hint: some types require attributes; did you forget [@none "..."], [@unit "..."], [@format "..."], [@repeated _ ~sep:"..."], [@pattern ...], or [@char ...]?|}
;;

let binding_name ~prefix = function
  | "t" -> prefix
  | type_name -> prefix ^ "_" ^ type_name
;;

let field_var_name key = "__arg_" ^ Ir.Hole_key.to_string key

let format_segments_with_holes format ~fields =
  Ir.Format.substitute
    format
    ~fields:(List.map fields ~f:(fun (key, value) -> key, (key, value)))
;;

let ascribe_with_error_message ~loc expr ~type_name ~expected_type =
  let type_name =
    match type_name with
    | Lident name | Ldot (_, name) -> Some name
    | Lapply _ -> None
  in
  let message = error_message_for_type type_name in
  [%expr ([%e expr] : [%t expected_type]) [@error_message [%e estring ~loc message]]]
;;

let strict_binding_name ~loc ~name = function
  | "t" -> name
  | type_name ->
    Location.raise_errorf ~loc "Expected a sweeksified type, got %s" type_name
;;

module Unstring = struct
  let prefix = "unstring"
  let binding_name = binding_name ~prefix

  let rec of_model ~loc : Unstring_from_re.Model.t -> expression = function
    | Literal text -> [%expr Unstring.lit [%e estring ~loc text]]
    | Sequence ts ->
      let parser_exprs = List.map ts ~f:(of_model ~loc) in
      [%expr Unstring.all_unit [%e elist ~loc parser_exprs]]
    | Alternative ts ->
      let parser_exprs = List.map ts ~f:(of_model ~loc) in
      [%expr Unstring.choice [%e elist ~loc parser_exprs]]
    | Repeat (t, ~lower, ~upper) ->
      let upper =
        match upper with
        | Some upper -> [%expr Incl [%e eint ~loc upper]]
        | None -> [%expr Unbounded]
      in
      [%expr
        Unstring.multiple
          [%e of_model ~loc t]
          ~bounds:(Incl [%e eint ~loc lower], [%e upper])]
    | Char char_set ->
      let pattern =
        List.map (Char_set.to_ranges char_set) ~f:(fun (a, b) ->
          if Char.equal a b
          then pchar ~loc a
          else ppat_interval ~loc (Pconst_char a) (Pconst_char b))
        |> List.reduce ~f:(ppat_or ~loc)
      in
      let expr =
        if [%compare.equal: Char_set.t] char_set Char_set.all
        then [%expr Any]
        else (
          match pattern with
          | None -> [%expr Not Any]
          | Some pattern ->
            [%expr
              Fun
                (function
                  | [%p pattern] -> true
                  | _ -> false)])
      in
      [%expr Unstring.char [%e expr]]
  ;;

  let build_format format ~loc ~fields ~combine =
    let { txt = segments; loc = _ } = format_segments_with_holes format ~fields in
    let parser_exprs, patterns =
      List.map segments ~f:(function
        | Pattern model -> of_model ~loc model, [%pat? ()]
        | Hole (key, parser) -> parser, pvar ~loc (field_var_name key)
        | Embed expression -> [%expr ([%e expression] : unit Unstring.t)], [%pat? ()])
      |> List.unzip
    in
    let function_body =
      List.map fields ~f:(fun (key, _) -> key, evar ~loc (field_var_name key)) |> combine
    in
    [%expr
      Unstring.map_hlist [%e elist ~loc parser_exprs] ~f:(fun [%p plist ~loc patterns] ->
        [%e function_body])]
  ;;

  let expr_of_format ~loc format =
    build_format format ~loc ~fields:[] ~combine:(fun _ -> [%expr ()])
  ;;

  let rec of_ir ~type_params ({ txt = ir; loc } : expression Ir.t loc) =
    match ir with
    | Custom custom -> custom
    | Type_var name ->
      (match Map.find type_params name with
       | Some param_name -> evar ~loc param_name
       | None -> Location.raise_errorf ~loc "Type variable '%s' not found" name)
    | Type { name; attrs = { repeated; none; unit; pattern; char }; args } ->
      let base = unapplied_type_constr_conv { txt = name; loc } ~f:binding_name ~loc in
      let labeled_args =
        [ Option.map repeated ~f:(fun { lower; upper; sep } ->
            let bound_expr = function
              | None -> [%expr Unbounded]
              | Some bound -> [%expr Incl [%e eint ~loc bound]]
            in
            ( Labelled "repeated"
            , [%expr
                { sep = [%e expr_of_format ~loc sep]
                ; bounds = [%e bound_expr lower], [%e bound_expr upper]
                }] ))
        ; Option.map none ~f:(fun none -> Labelled "none", expr_of_format ~loc none)
        ; Option.map unit ~f:(fun unit_ -> Labelled "pattern", expr_of_format ~loc unit_)
        ; Option.map pattern ~f:(fun pattern ->
            Labelled "pattern", expr_of_format ~loc pattern)
        ; Option.map char ~f:(fun char -> Labelled "char", char)
        ]
        |> List.filter_map ~f:Fn.id
      in
      let type_arg_exprs =
        List.map args ~f:(fun arg -> Nolabel, of_ir ~type_params arg)
      in
      pexp_apply ~loc base (labeled_args @ type_arg_exprs)
      |> ascribe_with_error_message
           ~loc
           ~type_name:name
           ~expected_type:[%type: _ Unstring.t]
    | Stringable { name; pattern } ->
      let of_string_expr =
        unapplied_type_constr_conv
          { txt = name; loc }
          ~f:(strict_binding_name ~loc ~name:"of_string")
          ~loc
      in
      [%expr
        Unstring.map
          ~f:[%e of_string_expr]
          (Unstring.capture [%e expr_of_format ~loc pattern])]
    | Format { fields; format; wrapper } ->
      let fields =
        match wrapper.join_method, wrapper.constructor, fields with
        | `Tuple, `None, [ (key, ir) ] -> [ key, of_ir ~type_params ir ]
        | _ -> List.map fields ~f:(fun (key, ir) -> key, of_ir ~type_params ir)
      in
      build_format format ~loc ~fields ~combine:(Wrapper.expression wrapper ~loc)
    | Variant variants ->
      (match List.map variants ~f:(of_ir ~type_params) with
       | [ parser ] -> parser
       | parsers -> [%expr Unstring.choice [%e elist ~loc parsers]])
    | Inherit { value; _ } ->
      [%expr Unstring.map [%e of_ir ~type_params value] ~f:(fun x -> (x :> _))]
  ;;
end

module Restring = struct
  let prefix = "restring"
  let binding_name = binding_name ~prefix

  let rec string_of_model ~loc : Unstring_from_re.Model.t -> expression = function
    | Literal text -> estring ~loc text
    | Sequence ts ->
      let string_parts = List.map ts ~f:(string_of_model ~loc) in
      [%expr Unstring.For_ppx.String.concat ~sep:"" [%e elist ~loc string_parts]]
    | Alternative [] ->
      Location.raise_errorf ~loc "This alternation is empty, making restring impossible"
    | Alternative (t :: _) -> string_of_model ~loc t
    | Repeat (_, ~lower:0, ~upper:_) -> [%expr ""]
    | Repeat (t, ~lower, ~upper:_) ->
      let t = string_of_model ~loc t in
      [%expr
        Unstring.For_ppx.String.concat
          ~sep:""
          (Unstring.For_ppx.List.create ~len:[%e eint ~loc lower] [%e t])]
    | Char _ -> Location.raise_errorf ~loc "Char sets are not yet supported in restring"
  ;;

  let build_format format ~loc ~fields =
    let { txt = segments; loc = _ } = format_segments_with_holes format ~fields in
    let string_parts =
      List.map segments ~f:(function
        | Pattern model -> string_of_model ~loc model
        | Hole (_key, expr) -> expr
        | Embed expression ->
          Location.raise_errorf
            ~loc:expression.pexp_loc
            "Cannot generate a restring for an embedded unstring")
    in
    match string_parts with
    | [] -> estring ~loc ""
    | [ single ] -> single
    | _ -> [%expr Unstring.For_ppx.String.concat ~sep:"" [%e elist ~loc string_parts]]
  ;;

  let expr_of_format ~loc format = build_format format ~loc ~fields:[]

  let rec of_ir ~type_params ({ txt = ir; loc } as ir_loc : expression Ir.t loc) =
    match ir with
    | Custom custom -> custom
    | Type_var name ->
      (match Map.find type_params name with
       | Some param_name -> evar ~loc param_name
       | None -> Location.raise_errorf ~loc "Type variable '%s' not found" name)
    | Type { name; attrs = { repeated; none; unit; pattern = _; char = _ }; args } ->
      let base = unapplied_type_constr_conv { txt = name; loc } ~f:binding_name ~loc in
      let labeled_args =
        [ Option.map repeated ~f:(fun { lower = _; upper = _; sep } ->
            Labelled "sep", expr_of_format ~loc sep)
        ; Option.map none ~f:(fun none -> Labelled "none", expr_of_format ~loc none)
        ; Option.map unit ~f:(fun unit_ -> Labelled "unit", expr_of_format ~loc unit_)
        ]
        |> List.filter_map ~f:Fn.id
      in
      let type_arg_exprs =
        List.map args ~f:(fun arg -> Nolabel, of_ir ~type_params arg)
      in
      pexp_apply ~loc base (labeled_args @ type_arg_exprs)
      |> ascribe_with_error_message
           ~loc
           ~type_name:name
           ~expected_type:[%type: _ -> string]
    | Stringable { name; pattern = _ } ->
      unapplied_type_constr_conv
        { txt = name; loc }
        ~f:(strict_binding_name ~loc ~name:"to_string")
        ~loc
    | Format _ | Variant _ | Inherit _ ->
      pexp_function_cases ~loc (cases_of_ir ~type_params ir_loc)

  and cases_of_ir ~type_params ({ txt = ir; loc } : expression Ir.t loc) =
    match ir with
    | Variant variants -> List.concat_map variants ~f:(cases_of_ir ~type_params)
    | Format { fields; format; wrapper } ->
      let pattern_fields =
        List.map fields ~f:(fun (key, _ir) -> key, pvar ~loc (field_var_name key))
      in
      let string_fields =
        List.map fields ~f:(fun (key, ir) ->
          key, [%expr [%e of_ir ~type_params ir] [%e evar ~loc (field_var_name key)]])
      in
      [ case
          ~lhs:(Wrapper.pattern wrapper ~loc pattern_fields)
          ~guard:None
          ~rhs:(build_format format ~loc ~fields:string_fields)
      ]
    | Inherit { type_; value } ->
      let type_longident =
        match type_.ptyp_desc with
        | Ptyp_constr (lid, _) -> lid
        | _ ->
          Location.raise_errorf
            ~loc
            "ppx_unstring: inherited polymorphic variant must be a named type"
      in
      [ case
          ~lhs:[%pat? [%p ppat_type ~loc type_longident] as __x]
          ~guard:None
          ~rhs:[%expr [%e of_ir ~type_params value] __x]
      ]
    | Custom _ | Type _ | Stringable _ | Type_var _ ->
      [ case
          ~lhs:[%pat? __x]
          ~guard:None
          ~rhs:[%expr [%e of_ir ~type_params { txt = ir; loc }] __x]
      ]
  ;;
end
