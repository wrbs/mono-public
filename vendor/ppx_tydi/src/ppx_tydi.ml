open Ppx_helpers.Base_lite
open Ppxlib

let reject_rec = function
  | Recursive -> Location.raise_errorf "[let rec] is not supported."
  | Nonrecursive -> ()
;;

(* Split a value binding into a pattern and an expression, reattaching any type constraint
   of the binding (e.g. [let%tydi { x } : ty = e]) to the pattern, where the type
   annotation can direct record-field disambiguation. *)
let pattern_and_expression_of_value_binding vb =
  let ghost loc = { loc with loc_ghost = true } in
  match vb.pvb_constraint with
  | Some (Pvc_constraint { locally_abstract_univars = []; typ }) ->
    ( Ast_builder.Default.ppat_constraint ~loc:(ghost vb.pvb_pat.ppat_loc) vb.pvb_pat typ
    , vb.pvb_expr )
  | Some (Pvc_coercion { ground; coercion }) ->
    ( vb.pvb_pat
    , Ast_builder.Default.pexp_coerce
        ~loc:(ghost vb.pvb_expr.pexp_loc)
        vb.pvb_expr
        ground
        coercion )
  | Some (Pvc_constraint { locally_abstract_univars = _ :: _; typ = _ }) | None ->
    vb.pvb_pat, vb.pvb_expr
;;

let expression_of_bindings ~loc bindings rhs =
  let open (val Ast_builder.make { loc with loc_ghost = true }) in
  let patterns, expressions = List.unzip bindings in
  pexp_match (pexp_tuple expressions) [ case ~lhs:(ppat_tuple patterns) ~guard:None ~rhs ]
;;

let extension =
  let pattern
    : ( payload
        , (pattern * expression) list -> expression -> expression
        , expression )
        Ast_pattern.t
    =
    let open Ast_pattern in
    single_expr_payload (pexp_let __ __ __)
    |> map2 ~f:(fun rec_flag bindings ->
      reject_rec rec_flag;
      List.map bindings ~f:pattern_and_expression_of_value_binding)
  in
  Extension.declare "tydi" Expression pattern (fun ~loc ~path:_ bindings rhs ->
    expression_of_bindings ~loc bindings rhs)
;;

let pattern_of_vars ~loc vars =
  let open (val Ast_builder.make { loc with loc_ghost = true }) in
  match vars with
  | [] -> punit
  | [ var ] -> ppat_var var
  | _ :: _ :: _ -> List.map vars ~f:ppat_var |> ppat_tuple
;;

let expression_of_vars ~loc vars =
  let open (val Ast_builder.make { loc with loc_ghost = true }) in
  match vars with
  | [] -> eunit
  | [ { txt; loc = _ } ] -> evar txt
  | _ :: _ :: _ -> List.map vars ~f:(fun { txt; loc = _ } -> evar txt) |> pexp_tuple
;;

let structure_item_extension =
  let pattern =
    let open Ast_pattern in
    pstr (pstr_value __ __ ^:: nil)
    |> map2 ~f:(fun rec_flag bindings ->
      reject_rec rec_flag;
      List.map bindings ~f:pattern_and_expression_of_value_binding)
  in
  Extension.declare_inline "tydi" Structure_item pattern (fun ~loc ~path:_ bindings ->
    let open (val Ast_builder.make { loc with loc_ghost = true }) in
    let vars =
      List.concat_map bindings ~f:(fun (pattern, _) ->
        let variables_of_pattern =
          object
            inherit [string loc list] Ast_traverse.fold as super

            method! pattern pattern acc =
              let acc = super#pattern pattern acc in
              match pattern.ppat_desc with
              (* We grab Ppat_alias as well to support things like:

                 {[
                   let%tydi ({ foo; bar } as r ) = <expression>
                 ]}

                 at the top level. *)
              | Ppat_var var | Ppat_alias (_, var) -> var :: acc
              | _ -> acc
          end
        in
        variables_of_pattern#pattern pattern []
        |> List.rev
           (* Typically the variables are distinct and the [stable_dedup] does nothing.
              However, because tydi is supposed to work variants as well, we dedup here to
              support things like:

              {[
                let (A foo | B foo) = <expression>
              ]}

              at the top level. *)
        |> List.stable_dedup ~compare:(fun a b -> String.compare a.txt b.txt))
    in
    [ pstr_value
        Nonrecursive
        [ value_binding
            ~pat:(pattern_of_vars ~loc vars)
            ~expr:(expression_of_bindings ~loc bindings (expression_of_vars ~loc vars))
        ]
    ])
;;

let () =
  Driver.register_transformation
    "tydi"
    ~rules:
      [ Context_free.Rule.extension extension
      ; Context_free.Rule.extension structure_item_extension
      ]
;;
