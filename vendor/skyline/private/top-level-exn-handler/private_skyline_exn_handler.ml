open! Core
open! Js_of_ocaml

let async_main_monitor_handler = ref ignore
let error_page_id = "skyline-top-level-exn-handler-error-page"

let () =
  Async_kernel.Monitor.detach_and_iter_errors Async_kernel.Monitor.main ~f:(fun exn ->
    !async_main_monitor_handler (Async_kernel.Monitor.extract_exn exn))
;;

let handle_top_level_exn exn =
  match Dom_html.getElementById_opt error_page_id with
  | Some (_ : Dom_html.element Js.t) -> ()
  | None ->
    let open Browser_types in
    let body = Browser_extra.Coercion.of_jsoo_html_element Dom_html.document##.body in
    let error_page =
      Virtual_dom.Vdom.Node.to_dom (Error_page.view ~id:error_page_id exn)
    in
    let (_ : node Js.t) = body##appendChild ~node:(error_page :> node Js.t) in
    (* Show the error page in the top layer, using popover. *)
    error_page##.popover := Js.some (Js.string "manual");
    error_page##showPopover ~options:Js.undefined
;;

let set_uncaught_exception_handler () =
  (Stdlib.Printexc.set_uncaught_exception_handler [@ocaml.alert "-unsafe_multidomain"])
    (fun exn backtrace ->
       handle_top_level_exn exn;
       Stdlib.Printexc.default_uncaught_exception_handler exn backtrace);
  async_main_monitor_handler := handle_top_level_exn
;;

let remove_uncaught_exception_handler () =
  (Stdlib.Printexc.set_uncaught_exception_handler [@ocaml.alert "-unsafe_multidomain"])
    Stdlib.Printexc.default_uncaught_exception_handler;
  async_main_monitor_handler := ignore
;;
