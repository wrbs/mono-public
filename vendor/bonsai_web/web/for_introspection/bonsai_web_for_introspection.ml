open! Core
module Incr_node = Incr_node
module Profiling = Profiling
module Rpc_effect_introspection = Rpc_effect_introspection
open Js_of_ocaml
module Page_hooks = Bonsai_introspection_protocol.Page_hooks

let run_top_level_side_effects =
  lazy
    (Lazy.force Rpc_effect_introspection.run_top_level_side_effects;
     Lazy.force Ppx_module_timer.run_top_level_side_effects;
     Lazy.force Incr_node.run_top_level_side_effects;
     Lazy.force Profiling.run_top_level_side_effects)
;;

let set_revision revision =
  Utils.set_global_property
    Page_hooks.Runtime.revision_var_name
    (Js.string revision : Js.js_string Js.t)
;;

let mark_app_is_bonsai () =
  Utils.set_global_property
    Page_hooks.Runtime.is_bonsai_application_var_name
    (Js.bool true : bool Js.t)
;;

let mark_app_started () =
  Utils.set_global_property
    Page_hooks.Runtime.has_started_var_name
    (Js.bool true : bool Js.t)
;;
