open! Core
open Js_of_ocaml
open Bonsai_introspection_protocol
module Page_hooks = Page_hooks.Ppx_module_timer

let readModuleTimerEvents () =
  Ppx_module_timer_runtime.For_introspection.timing_events_in_reverse_chronological_order
    ()
  |> List.map ~f:Startup_timing_protocol.Timing_event.Stable.of_latest
  |> [%sexp_of: Startup_timing_protocol.Timing_event.Stable.t list]
  |> Sexp.to_string_mach
  |> Js.string
;;

let init_global () =
  Utils.set_version (module Page_hooks);
  Utils.set_global_property
    Page_hooks.read_module_timing_events_var_name
    (Js.wrap_callback readModuleTimerEvents : (unit -> Js.js_string Js.t) Js.callback)
;;

let run_top_level_side_effects = lazy (init_global ())
