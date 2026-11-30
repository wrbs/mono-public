open! Base
open Ppxlib

module Longident = struct
  include Longident
  include Longident_util
end

type 'a t =
  { stri : structure_item
  ; params : (param_name:label * param_type:module_type * aux:'a) list
  ; output : output_str:structure * output_ty:module_type option
  }

let parse_pmod_functor mod_ =
  let rec parse_pmod_functor_loop mod_ acc =
    match mod_ with
    | Pmod_structure str ->
      Some (~params:(List.rev acc), ~output:(~output_str:str, ~output_ty:None))
    | Pmod_constraint
        ({ pmod_desc = Pmod_structure str; pmod_attributes = []; pmod_loc = _ }, mty, [])
      -> Some (~params:(List.rev acc), ~output:(~output_str:str, ~output_ty:mty))
    | Pmod_functor
        ( Named ({ txt = Some param_name; loc = _ }, param_type, [])
        , { pmod_desc = mod_; pmod_attributes = []; pmod_loc = _ } ) ->
      parse_pmod_functor_loop mod_ ((~param_name, ~param_type, ~aux:()) :: acc)
    | _ -> None
  in
  parse_pmod_functor_loop mod_ []
;;

let parse_one = function
  | { pstr_desc =
        Pstr_module
          { pmb_expr = { pmod_desc = Pmod_functor _ as mod_; _ }
          ; pmb_name = { txt = Some functor_name; loc = _ }
          ; pmb_attributes = []
          ; pmb_loc = _
          }
    ; pstr_loc = _
    } as stri ->
    (match parse_pmod_functor mod_ with
     | Some (~params, ~output) -> Some (functor_name, { stri; params; output })
     | None -> None)
  | _ -> None
;;

let collect_threaded_types ({ params; output = ~output_ty, ..; _ } as t) =
  let ident_arities = Hashtbl.create (module Longident) in
  let type_ident_collector =
    object
      inherit Ast_traverse.iter as super

      method! core_type_desc ty =
        (match ty with
         | Ptyp_constr ({ txt; loc = _ }, tys) ->
           Hashtbl.set ident_arities ~key:txt ~data:(List.length tys)
         | _ -> ());
        super#core_type_desc ty
    end
  in
  Option.iter output_ty ~f:type_ident_collector#module_type;
  let params =
    List.fold_right params ~init:[] ~f:(fun (~param_name, ~param_type, ~aux:()) acc ->
      let threaded_types =
        ident_arities
        |> Hashtbl.to_alist
        |> List.filter_map ~f:(fun (ident, arity) ->
          match Longident.root ident with
          | Some (root, ident_parts) when String.equal param_name root ->
            Some (~ident_parts, ~arity)
          | Some _ | None -> None)
        |> List.sort ~compare:[%compare: ident_parts:string list * arity:int]
      in
      type_ident_collector#module_type param_type;
      (~param_name, ~param_type, ~aux:threaded_types) :: acc)
  in
  { t with params }
;;
