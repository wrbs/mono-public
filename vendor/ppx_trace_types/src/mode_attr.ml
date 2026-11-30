open! Import

type t = string option

let of_string str = Some str
let empty = None

let wrap t expr =
  let loc = expr.pexp_loc in
  match t with
  | None -> expr
  | Some m ->
    let m = pexp_ident (Loc.make ~loc (Lident m)) ~loc in
    [%expr [%e expr] [@mode [%e m]]]
;;

let wrap_module t mod_ =
  let loc = mod_.pmod_loc in
  match t with
  | None -> mod_
  | Some m ->
    let m = pexp_ident (Loc.make ~loc (Lident m)) ~loc in
    let mode_attr =
      { attr_name = Loc.make ~loc "mode"
      ; attr_loc = loc
      ; attr_payload = PStr [%str [%e m]]
      }
    in
    { mod_ with pmod_attributes = mod_.pmod_attributes @ [ mode_attr ] }
;;
