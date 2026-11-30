open! Ppxlib

module Format_attr = struct
  type 'context t =
    { plain : ('context, Ir.Hole_key.t Ir.Format.t) Attribute.t
    ; pcre : ('context, Ir.Hole_key.t Ir.Format.t) Attribute.t
    ; any : ('context, Ir.Hole_key.t Ir.Format.t) Attribute.t
    ; embed : ('context, Ir.Hole_key.t Ir.Format.t) Attribute.t
    ; name : string
    }

  let any_format ~loc : _ Ir.Format.t =
    { txt = [ Pattern (Repeat (Char Char_set.all, ~lower:0, ~upper:None)) ]; loc }
  ;;

  let declare name context =
    let declare attribute_name default =
      Attribute.declare
        attribute_name
        context
        (Ast_pattern.single_expr_payload (Format_expression.ast_pattern ~default ()))
        Format_expression.parse
    in
    let any =
      Attribute.declare_with_attr_loc
        ("unstring.@" ^ name ^ ".any")
        context
        Ast_pattern.(pstr nil)
        (fun ~attr_loc -> any_format ~loc:attr_loc)
    in
    let embed =
      Attribute.declare
        ("unstring.@" ^ name ^ ".embed")
        context
        Ast_pattern.(single_expr_payload __)
        (fun expression ->
          { txt = [ Ir.Format.Segment.Embed expression ]; loc = expression.pexp_loc })
    in
    { plain = declare ("unstring." ^ name) `Plain
    ; pcre = declare ("unstring.@" ^ name ^ ".pcre") `Pcre
    ; any
    ; embed
    ; name
    }
  ;;

  let contraction_locations attribute =
    match attribute.attr_payload with
    | PStr
        [ { pstr_desc =
              Pstr_eval
                ( { pexp_desc =
                      Pexp_extension
                        ( { txt = ("pcre" | "embed") as shorthand
                          ; loc = extension_name_loc
                          }
                        , PStr [ { pstr_desc = Pstr_eval (_, []); _ } ] )
                  ; pexp_attributes = []
                  ; pexp_loc = extension_loc
                  ; pexp_loc_stack = []
                  ; _
                  }
                , [] )
          ; _
          }
        ]
    (* In [@format [%pcre ...]], the source between [format] and [pcre] is
         [ [%], which is three characters. Restrict the correction to this compact form so
         that replacing the prefix cannot also remove comments or unusual whitespace. *)
      when (not attribute.attr_loc.loc_ghost)
           && (not extension_loc.loc_ghost)
           && extension_name_loc.loc_start.pos_cnum
              - attribute.attr_name.loc.loc_end.pos_cnum
              <= 3 ->
      let prefix_loc =
        { attribute.attr_name.loc with loc_end = extension_name_loc.loc_end }
      in
      let closing_loc =
        { extension_loc with
          loc_start =
            { extension_loc.loc_end with pos_cnum = extension_loc.loc_end.pos_cnum - 1 }
        }
      in
      Some (shorthand, prefix_loc, closing_loc)
    | _ -> None
  ;;

  let hole_shorthand attribute =
    match attribute.attr_payload with
    | PStr
        [ { pstr_desc =
              Pstr_eval
                ( ({ pexp_desc = Pexp_constant (Pconst_string (string, _, _)); _ } as
                   expression)
                , [] )
          ; _
          }
        ] ->
      (match Base.String.chop_prefix string ~prefix:"%{" with
       | None -> None
       | Some string ->
         (match Base.String.chop_suffix string ~suffix:"}" with
          | None -> None
          | Some hole ->
            let hole = Base.String.strip hole in
            let is_valid_field_name =
              (not (Base.String.is_empty hole))
              && Base.String.for_all hole ~f:(fun char ->
                Base.Char.is_alphanum char || Char.equal char '_')
            in
            let is_identifier =
              is_valid_field_name
              && (Base.Char.is_lowercase hole.[0] || Char.equal hole.[0] '_')
              && not (Keyword.is_keyword hole)
            in
            let is_positive_integer =
              is_valid_field_name
              &&
              match Base.Int.of_string_opt hole with
              | None -> false
              | Some number -> number > 0
            in
            if (not expression.pexp_loc.loc_ghost)
               && (String.equal hole "_" || is_identifier || is_positive_integer)
            then Some (expression.pexp_loc, hole)
            else None))
    | _ -> None
  ;;

  let register_shorthand_corrections t attributes =
    List.iter
      (fun attribute ->
        if String.equal attribute.attr_name.txt t.name
           || String.equal attribute.attr_name.txt ("unstring." ^ t.name)
        then (
          match contraction_locations attribute, hole_shorthand attribute with
          | Some (shorthand, prefix_loc, closing_loc), _ ->
            Driver.register_correction
              ~loc:prefix_loc
              ~repl:(attribute.attr_name.txt ^ "." ^ shorthand);
            Driver.register_correction ~loc:closing_loc ~repl:""
          | None, Some (loc, hole) -> Driver.register_correction ~loc ~repl:hole
          | None, None -> ()))
      attributes
  ;;

  let get t context =
    let formats =
      List.filter_map
        (fun format -> format)
        [ Attribute.get t.plain context
        ; Attribute.get t.pcre context
        ; Attribute.get t.any context
        ; Attribute.get t.embed context
        ]
    in
    match formats with
    | [] -> None
    | [ format ] -> Some format
    | _ :: format :: _ ->
      Location.raise_errorf
        ~loc:format.loc
        "Cannot use more than one of [@%s], [@%s.pcre], [@%s.any], and [@%s.embed]"
        t.name
        t.name
        t.name
        t.name
  ;;
end

let format = Format_attr.declare "format" Attribute.Context.constructor_declaration
let format_rtag = Format_attr.declare "format" Attribute.Context.rtag
let format_type = Format_attr.declare "format" Attribute.Context.core_type
let format_type_decl = Format_attr.declare "format" Attribute.Context.type_declaration
let unit = Format_attr.declare "unit" Attribute.Context.core_type
let none = Format_attr.declare "none" Attribute.Context.core_type
let stringable = Format_attr.declare "stringable" Attribute.Context.core_type

let custom_unstring_core_type =
  Attribute.declare
    "unstring.custom"
    Attribute.Context.core_type
    Ast_pattern.(single_expr_payload __)
    (fun x -> x)
;;

let custom_restring_core_type =
  Attribute.declare
    "unstring.custom_restring"
    Attribute.Context.core_type
    Ast_pattern.(single_expr_payload __)
    (fun x -> x)
;;

module Repeated = struct
  type t =
    { lower : int option
    ; upper : int option
    ; sep : Format_expression.t
    }

  (* Accepts the following:
     {v
        _ ~sep:"something" (* None, None, "something" *)
        2 _ ~sep:"something" (* Some 2, None, "something" *)
        _ 3 ~sep:"something" (* None, Some 3, "something" *)
        2 3 ~sep:"something" (* Some 2, Some 3, "something" *)
     v}
  *)
  let ast_pattern =
    let wildcard () = Ast_pattern.pexp_hole in
    let sep () =
      Ast_pattern.(
        pair (labelled (string "sep")) (Format_expression.ast_pattern ~default:`Plain ()))
    in
    let bound () = Ast_pattern.(alt_option (eint __) (wildcard ())) in
    let none_none =
      Ast_pattern.map1
        Ast_pattern.(pexp_apply (wildcard ()) (sep () ^:: nil))
        ~f:(fun sep -> { lower = None; upper = None; sep })
    in
    let bounds =
      Ast_pattern.map3
        Ast_pattern.(pexp_apply (bound ()) (no_label (bound ()) ^:: sep () ^:: nil))
        ~f:(fun lower upper sep -> { lower; upper; sep })
    in
    Ast_pattern.(none_none ||| bounds)
  ;;

  let parse { lower; upper; sep } : Ir.Repeated.t =
    { lower; upper; sep = Format_expression.parse sep }
  ;;
end

let repeated =
  Attribute.declare
    "unstring.repeated"
    Attribute.Context.core_type
    (Ast_pattern.single_expr_payload Repeated.ast_pattern)
    Repeated.parse
;;

let pattern = Format_attr.declare "pattern" Attribute.Context.core_type

let char =
  Attribute.declare
    "unstring.char"
    Attribute.Context.core_type
    Ast_pattern.(single_expr_payload __)
    (fun x -> x)
;;
