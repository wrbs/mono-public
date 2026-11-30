open! Stdppx
open! Ppxlib
open! Ast_builder.Default

let ppx_name = "ppx_let_mutable"
let extension_name = "mutable"

let expand_binding ~loc var expr body =
  Ppxlib_jane.Ast_builder.Default.pexp_let
    ~loc
    Mutable
    Nonrecursive
    [ value_binding ~loc ~pat:(ppat_var ~loc var) ~expr ]
    body
;;

let expand_read ~loc:_ ident_expr = ident_expr
let expand_write ~loc name value = pexp_setvar ~loc name value

let expand_let ~loc mut_flag rec_flag binds body =
  match mut_flag with
  | Mutable ->
    [%expr [%ocaml.error "let%mutable bindings must not have the [mutable] keyword"]]
  | Immutable ->
    (match rec_flag with
     | Recursive -> [%expr [%ocaml.error "let%mutable bindings must be non-recursive"]]
     | Nonrecursive ->
       (match binds with
        | [] | _ :: _ :: _ ->
          [%expr [%ocaml.error "let%mutable must have exactly one binding"]]
        | [ bind ] ->
          (match bind with
           | { pvb_pat = { ppat_desc = Ppat_var var; _ }; pvb_expr = expr; _ } ->
             expand_binding ~loc var expr body
           | _ -> [%expr [%ocaml.error "let%mutable must bind a variable"]])))
;;

let expand payload_expr =
  let loc = payload_expr.pexp_loc in
  match Ppxlib_jane.Shim.Expression_desc.of_parsetree payload_expr.pexp_desc ~loc with
  | Pexp_ident { txt = Lident (_ : string); loc = _ } -> expand_read ~loc payload_expr
  | Pexp_setvar (name, value) -> expand_write ~loc name value
  | Pexp_let (mut_flag, rec_flag, binds, body) ->
    expand_let ~loc mut_flag rec_flag binds body
  | _ -> [%expr [%ocaml.error "unsupported payload for %mutable"]]
;;

let extension =
  Extension.V3.declare
    extension_name
    Extension.Context.expression
    Ast_pattern.(single_expr_payload __)
    (fun ~ctxt:_ payload_expr -> expand payload_expr)
;;

let registered =
  Driver.register_transformation ppx_name ~rules:[ Context_free.Rule.extension extension ]
;;
