open! Import

module Shared = struct
  type pat =
    | Any
    | Var of string loc
    | As of pat * string loc
    | Record of (longident_loc * pat) list

  type parsed =
    { original_pat : pattern
    ; record : (longident_loc * pat) list
    ; modes : string list
    ; bound_expr : expression
    ; rhs : expression
    }

  let rec all = function
    | [] -> Some []
    | None :: _ -> None
    | Some x :: xs ->
      (match all xs with
       | Some xs -> Some (x :: xs)
       | None -> None)
  ;;

  let supported (instance : Instance.t) : Supported.t =
    match
      List.filter_map instance.modes ~f:(fun (axis, mode) ->
        if String.equal mode (Template_modes.default axis) then None else Some mode)
    with
    | [] -> Yes
    | _ :: _ as non_default_modes ->
      let did_you_mean = { instance with modes = [] } in
      No_because
        (Printf.sprintf
           "Using [[@mode]] attributes to change the behavior of product destruction is \
            not supported. Did you mean to use syntax like\n\n\
           \  let%%%s { foo } @ %s = bar in\n\
           \  baz\n\n\
            instead?"
           (Instance.extension_name ~explicit:false did_you_mean)
           (String.concat ~sep:" " non_default_modes))
  ;;

  let rec match_field_patterns fields =
    fields
    |> List.map ~f:(fun (lident, pat) ->
      pat |> match_pattern |> Option.map ~f:(fun pat -> lident, pat))
    |> all

  and match_pattern = function
    | [%pat? _] -> Some Any
    | { ppat_desc = Ppat_var var; _ } -> Some (Var var)
    | { ppat_desc = Ppat_alias (pat, var); _ } ->
      pat |> match_pattern |> Option.map ~f:(fun pat -> As (pat, var))
    | { ppat_desc = Ppat_record_unboxed_product (fields, _); _ } ->
      fields |> match_field_patterns |> Option.map ~f:(fun fields -> Record fields)
    | _ -> None
  ;;

  let match_ ~match_record ~match_all:_ ~match_triggers:_ = function
    | { pexp_desc =
          Pexp_let
            ( Immutable
            , Nonrecursive
            , [ { pvb_is_poly = false
                ; pvb_pat = original_pat
                ; pvb_expr = bound_expr
                ; pvb_constraint = None
                ; pvb_modes = modes
                ; pvb_attributes = []
                ; pvb_loc = _
                }
              ]
            , rhs )
      ; _
      } ->
      let modes = List.map modes ~f:(fun { txt = Mode mode; loc = _ } -> mode) in
      original_pat
      |> match_record
      |> Option.bind ~f:match_field_patterns
      |> Option.map ~f:(fun record -> { original_pat; record; modes; bound_expr; rhs })
    | _ -> None
  ;;

  (* Given a [pat] bound to a pure expression [bound_expr], translate the match to an
     equivalent list of [pattern * expression] bindings. The bindings are sequential, i.e.
     future expressions can reference identifiers bound in past patterns.

     The invariant that [bound_expr] is pure is guaranteed by making [bound_expr] a
     [pexp_ident] everywhere.
  *)
  let rec extract_bindings ~loc instance pat bound_expr =
    let pat_and_exp var =
      ppat_var ~loc:var.loc var, pexp_ident ~loc:var.loc { txt = Lident var.txt; loc }
    in
    match pat with
    | Any -> []
    | Var var ->
      let this_pat, _ = pat_and_exp var in
      [ this_pat, bound_expr ]
    | As (pat, var) ->
      let this_pat, this_exp = pat_and_exp var in
      (this_pat, bound_expr) :: extract_bindings ~loc instance pat this_exp
    | Record fields ->
      extract_field_bindings ~loc instance fields ~field_ptr:(fun ~loc lident ->
        Deepen.deepen ~loc instance bound_expr [ Uaccess_unboxed_field lident ])

  (* Bind a fresh variable to a ptr/addr into each record field (as produced by
     [field_ptr]), followed by the bindings extracted from the corresponding sub-pattern.
     We skip fields whose sub-patterns bind to [_]. *)
  and extract_field_bindings ~loc instance fields ~field_ptr =
    List.concat_map fields ~f:(fun (lident, pat) ->
      let this_pat, this_exp =
        Ppx_helpers.gen_var_pat_and_exp ~loc ~prefix:"ppx_ox_destruct" ()
      in
      match extract_bindings ~loc instance pat this_exp with
      | [] -> []
      | _ :: _ as bindings -> (this_pat, field_ptr ~loc lident) :: bindings)
  ;;

  let transform
    ~loc
    ~field_ptr
    ~matched_ty
    (instance_for_t : Instance.t)
    { original_pat; record; modes; bound_expr; rhs }
    =
    match
      modes
      |> List.map ~f:(fun mode ->
        match Template_modes.of_mode mode with
        | Some axis -> Ok (axis, mode)
        | None -> Error mode)
      |> Result.all
    with
    | Error bad_mode ->
      Astlib.Location.Error.make
        ~sub:[]
        { txt = Printf.sprintf "ppx_ox: ppx_ox does not support mode [%s]" bad_mode; loc }
      |> Ppxlib_ast.Location_error.to_extension
      |> pexp_extension ~loc
    | Ok modes ->
      let instance = { instance_for_t with modes } in
      bind_in ~loc ~prefix:"ppx_ox_destruct" bound_expr (fun bound_expr ->
        wrap_exhaustiveness_check
          ~loc
          ~matched_ty
          original_pat
          bound_expr
          (extract_field_bindings
             ~loc
             instance
             record
             ~field_ptr:(field_ptr bound_expr instance)
           |> List.fold_right ~init:rhs ~f:(fun (pat, exp) rhs ->
             [%expr
               let [%p pat] = [%e exp] in
               [%e rhs]])))
  ;;
end

module Unboxed = struct
  include Shared

  let match_ =
    match_ ~match_record:(function
      | { ppat_desc = Ppat_record_unboxed_product (fields, _); _ } -> Some fields
      | _ -> None)
  ;;

  let transform ~loc ~path:_ instance parsed =
    transform
      ~loc
      ~matched_ty:(Instance.runtime_type instance)
      ~field_ptr:(fun bound_expr instance ~loc lident ->
        Deepen.deepen ~loc instance bound_expr [ Uaccess_unboxed_field lident ])
      instance
      parsed
  ;;
end

module Boxed = struct
  include Shared

  let supported (instance : Instance.t) =
    match instance with
    | { ext = Ext; _ } -> Supported.no_ext_into_ocaml_values instance
    | { ox_type = Ptr | Addr; ext = Gen; mut = Mut | Imm; modes = _; safety = _ } ->
      supported instance
  ;;

  let match_ =
    match_ ~match_record:(function
      | { ppat_desc = Ppat_record (fields, _); _ } -> Some fields
      | _ -> None)
  ;;

  let transform ~loc ~path:_ instance parsed =
    transform
      ~loc
      ~matched_ty:(fun ~loc:_ ty -> ty)
      ~field_ptr:(fun bound_expr instance ~loc lident ->
        Of_idx.of_idx ~loc instance bound_expr (Baccess_field lident) [])
      instance
      parsed
  ;;
end
