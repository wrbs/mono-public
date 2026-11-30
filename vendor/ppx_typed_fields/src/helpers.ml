open Ppx_helpers.Base_lite
open Ppxlib
open Ast_builder.Default
open Ppxlib_jane

let ptyp_var_any ~loc name =
  Ast_builder.Default.Latest.ptyp_var
    ~loc
    name
    (Some { pjka_loc = loc; pjka_desc = Pjk_abbreviation { txt = Lident "any"; loc } })
;;

let apply_functor ~loc functor_ args =
  match args with
  | [] -> None
  | _ :: _ ->
    Some
      (List.fold args ~init:functor_ ~f:(fun functor_ arg -> pmod_apply ~loc functor_ arg))
;;
