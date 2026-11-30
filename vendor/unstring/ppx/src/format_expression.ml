open! Base
open! Ppxlib

type atom =
  | Plain of string
  | Pcre of
      { pattern : string
      ; flags : Re.Pcre.flag list
      }
  | Hole of [ `Underscore | `Named of string | `Numbered of int ]
  | Embed of expression

type t = atom list loc

let pcre_flag_argument name expression =
  match name, expression with
  | "caseless", [%expr caseless] -> `CASELESS
  | "dotall", [%expr dotall] -> `DOTALL
  | _ ->
    Location.raise_errorf
      ~loc:expression.pexp_loc
      "PCRE flags must be written as ~caseless or ~dotall"
;;

let positive_hole_number string ~loc =
  match Int.of_string_opt string with
  | Some number ->
    if number > 0
    then number
    else
      Location.raise_errorf
        ~loc
        "Numbered holes are 1-indexed and must be positive, got: %d"
        number
  | None -> Location.raise_errorf ~loc "Invalid numbered hole: %s" string
;;

let rec atoms_of_expression expression ~interpretation =
  match expression with
  | { pexp_desc = Pexp_constant (Pconst_string (string, _, _)); _ } ->
    (match interpretation with
     | `Plain -> [ Plain string ]
     | `Pcre flags -> [ Pcre { pattern = string; flags } ])
  | { pexp_desc = Pexp_constant (Pconst_integer (string, None)); _ } ->
    [ Hole (`Numbered (positive_hole_number string ~loc:expression.pexp_loc)) ]
  | { pexp_desc = Pexp_ident { txt = Lident name; _ }; _ } -> [ Hole (`Named name) ]
  | [%expr _] -> [ Hole `Underscore ]
  | { pexp_desc = Pexp_apply (first, arguments); _ } ->
    let expressions =
      first
      :: List.map arguments ~f:(function
        | Nolabel, expression -> expression
        | (Labelled _ | Optional _), expression ->
          Location.raise_errorf
            ~loc:expression.pexp_loc
            "Format expression segments cannot be labelled")
    in
    List.concat_map expressions ~f:(atoms_of_expression ~interpretation)
  | [%expr [%plain [%e? expression]]] ->
    atoms_of_expression expression ~interpretation:`Plain
  | [%expr [%pcre [%e? expression]]] -> atoms_of_pcre_expression expression
  | [%expr [%embed [%e? expression]]] -> [ Embed expression ]
  | _ ->
    Location.raise_errorf
      ~loc:expression.pexp_loc
      "Expected a string, hole, [%%plain ...], [%%pcre ...], or [%%embed ...]"

and atoms_of_pcre_expression expression =
  let flags, segments =
    match expression.pexp_desc with
    | Pexp_apply (first, arguments) ->
      List.partition_map ((Nolabel, first) :: arguments) ~f:(function
        | Nolabel, expression -> Second expression
        | Labelled name, expression -> First (pcre_flag_argument name expression)
        | Optional _, expression ->
          Location.raise_errorf ~loc:expression.pexp_loc "PCRE flags cannot be optional")
    | _ -> [], [ expression ]
  in
  List.concat_map segments ~f:(atoms_of_expression ~interpretation:(`Pcre flags))
;;

let ast_pattern ~default () =
  Ast_pattern.map1 Ast_pattern.__ ~f:(fun expression ->
    let loc =
      match expression.pexp_desc with
      | Pexp_constant (Pconst_string (_, loc, _)) -> loc
      | _ -> expression.pexp_loc
    in
    let txt =
      match default with
      | `Plain -> atoms_of_expression expression ~interpretation:`Plain
      | `Pcre -> atoms_of_pcre_expression expression
    in
    { txt; loc })
;;

let add_literal string ~start ~until ~acc =
  if start >= until
  then acc
  else `Literal (String.sub string ~pos:start ~len:(until - start)) :: acc
;;

let validate_field_name raw_content ~loc =
  let name = String.strip raw_content in
  if not (String.for_all name ~f:(fun c -> Char.is_alphanum c || Char.equal c '_'))
  then Location.Error.raise (Location.Error.createf ~loc "invalid field name: %S" name);
  name
;;

(* Find the next special sequence starting at [pos]: either [%%] (escape) or [%{]
   (interpolation). Returns [None] if no special sequence is found.

   A lone [%] (not followed by [%] or [{]) is treated as a literal character and does not
   need escaping. Only [%{] has special meaning; [%%] is the escape for a literal [%]
   before [{]. *)
let find_next_special string ~pos =
  let len = String.length string in
  let rec scan i =
    if i + 1 >= len
    then None
    else if Char.equal string.[i] '%'
    then (
      match string.[i + 1] with
      | '%' -> Some (`Escape, i)
      | '{' -> Some (`Interp, i)
      | _ -> scan (i + 1))
    else scan (i + 1)
  in
  scan pos
;;

let parse_interpolation string ~loc ~content_start =
  match String.substr_index string ~pos:content_start ~pattern:"}" with
  | None -> Location.raise_errorf ~loc "unterminated %%{"
  | Some close_pos ->
    let raw_content =
      String.sub string ~pos:content_start ~len:(close_pos - content_start)
    in
    let name = validate_field_name raw_content ~loc in
    close_pos + 1, name
;;

let rec parse_raw string ~loc ~pos ~acc =
  let len = String.length string in
  match find_next_special string ~pos with
  | None ->
    let acc = add_literal string ~start:pos ~until:len ~acc in
    List.rev acc
  | Some (`Escape, esc_pos) ->
    let acc = add_literal string ~start:pos ~until:esc_pos ~acc in
    let acc = `Literal "%" :: acc in
    parse_raw string ~loc ~pos:(esc_pos + 2) ~acc
  | Some (`Interp, interp_pos) ->
    let acc = add_literal string ~start:pos ~until:interp_pos ~acc in
    let next_pos, name =
      parse_interpolation string ~loc ~content_start:(interp_pos + 2)
    in
    let hole =
      match name with
      | "_" -> `Underscore
      | name ->
        (match Int.of_string_opt name with
         | Some _ -> `Numbered (positive_hole_number name ~loc)
         | None -> `Named name)
    in
    let acc = `Hole hole :: acc in
    parse_raw string ~loc ~pos:next_pos ~acc
;;

let model_of_atom atom ~loc =
  match atom with
  | Plain string -> Unstring_from_re.Model.Literal string
  | Pcre { pattern; flags } ->
    let re =
      match Re.Pcre.re_result ~flags pattern with
      | Ok re -> re
      | Error `Parse_error -> Location.raise_errorf ~loc "Invalid PCRE: %S" pattern
      | Error `Not_supported ->
        Location.raise_errorf ~loc "Unsupported PCRE syntax: %S" pattern
    in
    (match Unstring_from_re.of_re_t re with
     | Ok model -> model
     | Error error ->
       Location.raise_errorf
         ~loc
         "PCRE pattern %S cannot be converted to an Unstring parser: %s"
         pattern
         (Error.to_string_hum error))
  | Hole _ | Embed _ ->
    Location.raise_errorf ~loc "Internal error: expected a plain or PCRE atom"
;;

let classify raw_parts ~loc =
  let unnamed_hole_count =
    List.count raw_parts ~f:(function
      | `Hole (`Underscore | `Numbered _) -> true
      | `Literal _ | `Pattern _ | `Embed _ | `Hole (`Named _) -> false)
  in
  List.map raw_parts ~f:(function
    | `Literal lit -> Ir.Format.Segment.Pattern (Literal lit)
    | `Pattern atom -> Ir.Format.Segment.Pattern (model_of_atom atom ~loc)
    | `Embed expression -> Ir.Format.Segment.Embed expression
    | `Hole `Underscore ->
      if unnamed_hole_count > 1
      then
        Location.raise_errorf
          ~loc
          "Cannot use %%{_} if there's more than one unnamed hole, found %d such holes."
          unnamed_hole_count
      else Ir.Format.Segment.Hole (Ir.Hole_key.Number 1)
    | `Hole (`Numbered n) ->
      if n > unnamed_hole_count
      then
        Location.raise_errorf
          ~loc
          "Used %d in a numbered hole, but there %s only %d numbered %s."
          n
          (if unnamed_hole_count = 1 then "is" else "are")
          unnamed_hole_count
          (if unnamed_hole_count = 1 then "hole" else "holes")
      else Hole (Ir.Hole_key.Number n)
    | `Hole (`Named name) -> Hole (Ir.Hole_key.Label name))
;;

let parse ({ txt = atoms; loc } : t) =
  let raw_parts =
    List.concat_map atoms ~f:(function
      | Plain string -> parse_raw string ~loc ~pos:0 ~acc:[]
      | Pcre ({ pattern; _ } as pcre) ->
        if String.is_empty pattern then [] else [ `Pattern (Pcre pcre) ]
      | Hole key -> [ `Hole key ]
      | Embed expression -> [ `Embed expression ])
  in
  { txt = classify raw_parts ~loc; loc }
;;
