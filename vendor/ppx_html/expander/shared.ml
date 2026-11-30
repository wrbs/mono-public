open! Base
open Ppxlib
open Ast_builder.Default

let html_syntax = "Html_syntax"

let html_syntax ~html_syntax_module : Longident.t =
  match html_syntax_module with
  | None -> Lident html_syntax
  | Some id -> Ldot (Ldot (id.txt, html_syntax), html_syntax)
;;

let html_syntax_fn ~loc ~html_syntax_module ~submodule ~primitive fn =
  let submodule_lid : Longident.t = Ldot (html_syntax ~html_syntax_module, submodule) in
  let fn_module_lid : Longident.t =
    if primitive then Ldot (submodule_lid, "Primitives") else submodule_lid
  in
  let lid : Longident.t = Ldot (fn_module_lid, fn) in
  pexp_ident ~loc (Located.mk ~loc lid)
;;

let node_fn ~loc ~html_syntax_module ~primitive fn =
  html_syntax_fn ~loc ~html_syntax_module ~submodule:"Node" ~primitive fn
;;

let attr_fn ~loc ~html_syntax_module ~primitive fn =
  html_syntax_fn ~loc ~html_syntax_module ~submodule:"Attr" ~primitive fn
;;

let unescaped_html_fn ~loc ~html_syntax_module =
  html_syntax_fn
    ~loc
    ~html_syntax_module
    ~submodule:"Unescaped_html"
    ~primitive:false
    "create"
;;

module Text_node_kind = struct
  type t =
    | Default
    | Unescaped_kernel

  let create ~(runtime_kind : Runtime_kind.t) value =
    match runtime_kind, value with
    | Kernel, `Unescaped -> Unescaped_kernel
    | _ -> Default
  ;;

  let default = Default
end

let text_node_fn ~loc ~html_syntax_module (behavior : Text_node_kind.t) =
  match behavior with
  | Unescaped_kernel ->
    (* The unescaped html function only exists within [ppx_html_kernel] *)
    unescaped_html_fn ~loc ~html_syntax_module
  | Default -> node_fn ~loc ~html_syntax_module ~primitive:true "text"
;;

let attr_fn_with_create ~loc ~html_syntax_module fn =
  let create =
    html_syntax_fn ~loc ~html_syntax_module ~submodule:"Attr" "create" ~primitive:true
  in
  let name = Ast_helper.Exp.constant ~loc (Ast_helper.Const.string ~loc fn) in
  [%expr [%e create] [%e name]]
;;

let virtual_dom_t_type ~loc ~submodule =
  let lid : Longident.t loc =
    { txt = Ldot (Ldot (Ldot (Lident "Virtual_dom", "Vdom"), submodule), "t"); loc }
  in
  ptyp_constr ~loc lid []
;;

let attr_t_type ~loc = virtual_dom_t_type ~loc ~submodule:"Attr"
let node_t_type ~loc = virtual_dom_t_type ~loc ~submodule:"Node"
