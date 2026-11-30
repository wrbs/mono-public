open! Base
open Ppxlib
open Result.Let_syntax

type t =
  { bound_name : label
  ; loc : location
  ; application : applied_name:label * args:module_expr list
  }

let parsing_error =
  Printf.sprintf
    "failed initial parsing validation:\n\
     %s\n\n\
     prefix must contain only functor definitions with named params\n\
     suffix must contain only named functor applications"
;;

let parse_pmod_apply ~loc mod_ =
  let rec parse_pmod_apply_loop ~loc mod_ acc =
    match mod_ with
    | Pmod_apply ({ pmod_desc = lhs; pmod_loc = loc; pmod_attributes = [] }, rhs) ->
      let acc = rhs :: acc in
      (match lhs with
       | Pmod_ident { txt = Lident applied_name; loc = _ } -> Ok (~applied_name, ~args:acc)
       | _ -> parse_pmod_apply_loop ~loc lhs acc)
    | _ -> Error (~loc, parsing_error "expected [pmod_apply]")
  in
  parse_pmod_apply_loop ~loc mod_ []
;;

let parse_one = function
  | { pstr_desc =
        Pstr_module
          { pmb_expr = { pmod_desc = mod_; pmod_loc = _; pmod_attributes = [] }
          ; pmb_attributes = []
          ; pmb_name = { txt = Some bound_name; loc = _ }
          ; pmb_loc = loc
          }
    ; pstr_loc = _
    } ->
    let%map application = parse_pmod_apply ~loc mod_ in
    { bound_name; loc; application }
  | { pstr_desc = _; pstr_loc } ->
    Error (~loc:pstr_loc, parsing_error "expected [pstr_module]")
;;
