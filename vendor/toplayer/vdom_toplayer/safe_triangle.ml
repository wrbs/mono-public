open! Core
open! Virtual_dom
open Js_of_ocaml
module Portal = Bonsai_web_portal_private

(* Enable this to visually render the triangle for debugging. *)
let show_triangle_for_debugging = false

let debug_colors =
  if show_triangle_for_debugging
  then Vdom.Attr.string_property "fill" "rgb(255 0 0 / 0.3)"
  else Vdom.Attr.string_property "fill" "rgb(0 0 0 / 0.0)"
;;

(* The triangle is removed if the pointer sits idle inside it for this long without
   reaching the submenu. *)
let idle_timeout_span = Time_ns.Span.of_int_ms 500

(* The triangle is removed once the pointer has backed away from the submenu by this many
   pixels. *)
let reversal_threshold_px = 5

(* The pointer edge of the triangle (at the pointer) is widened by extending it this many
   pixels above and below the pointer, giving vertical margin for leaving the trigger at
   an angle. *)
let pointer_edge_vertical_margin_px = 4

let horizontal_gap_to_submenu ~pointer_x ~submenu_left ~submenu_right =
  if submenu_left > pointer_x
  then submenu_left - pointer_x (* submenu is to the right of the pointer *)
  else pointer_x - submenu_right (* submenu is to the left of the pointer *)
;;

let num_to_int number = Float.to_int (Js.to_float number)

module Hook = struct
  module Impl = struct
    module State = struct
      type t =
        { mutable submenu_id : string
        ; portal : Portal.t ref
        ; mouse_move_handler : Dom_html.event_listener_id
        ; idle_timeout : Testable_timeout.handle option ref
        }
    end

    module Input = struct
      type t = string [@@deriving sexp_of]

      let combine _ _ = failwith "BUG: Can't combine multiple safe triangles"
    end

    let draw
      ~destroy
      ~on_pointer_move
      ~(event : Dom_html.mouseEvent Js.t)
      ~(submenu : Dom_html.element Js.t)
      =
      let client_rect = submenu##getBoundingClientRect in
      let pointer_x = num_to_int event##.clientX in
      let pointer_y = num_to_int event##.clientY in
      let submenu_left = num_to_int client_rect##.left in
      let submenu_right = num_to_int client_rect##.right in
      let submenu_top = num_to_int client_rect##.top in
      let submenu_bottom = num_to_int client_rect##.bottom in
      (* x of the submenu edge nearest the pointer. The path's opposite edge runs along
         this edge, and its pointer edge is at the pointer. *)
      let near_x = if submenu_left > pointer_x then submenu_left else submenu_right in
      let pointer_edge_top_y = pointer_y - pointer_edge_vertical_margin_px in
      let pointer_edge_bottom_y = pointer_y + pointer_edge_vertical_margin_px in
      (* The SVG's bounding box, in viewport coordinates, must contain both the pointer
         edge and the submenu's near edge. *)
      let svg_left = Int.min pointer_x near_x in
      let svg_top = Int.min pointer_edge_top_y submenu_top in
      let svg_bottom = Int.max pointer_edge_bottom_y submenu_bottom in
      let svg_width = Int.max pointer_x near_x - svg_left in
      let svg_height = svg_bottom - svg_top in
      (* The corners of the path, relative to the SVG's bounding box. *)
      let pointer_edge_x = pointer_x - svg_left in
      let opposite_edge_x = near_x - svg_left in
      let pointer_edge_top_y = pointer_edge_top_y - svg_top in
      let pointer_edge_bottom_y = pointer_edge_bottom_y - svg_top in
      let opposite_edge_top_y = submenu_top - svg_top in
      let opposite_edge_bottom_y = submenu_bottom - svg_top in
      Vdom.Node.create_svg
        "svg"
        ~attrs:
          [ Css_gen.(
              position `Fixed
              @> width (`Px svg_width)
              @> height (`Px svg_height)
              @> z_index 9999
              @> top (`Px svg_top)
              @> left (`Px svg_left)
              @> create ~field:"pointer-events" ~value:"none")
            |> Vdom.Attr.style
          ; Vdom.Attr.on_contextmenu_js_of_ocaml
              (const (Vdom.Effect.Prevent_default [@alert "-deprecated"]))
          ]
        [ Vdom.Node.create_svg
            "path"
            ~attrs:
              [ debug_colors
              ; Vdom.Attr.style (Css_gen.create ~field:"pointer-events" ~value:"auto")
              ; Vdom.Attr.on_mouseout_js_of_ocaml (fun (_ : Dom_html.mouseEvent Js.t) ->
                  destroy)
              ; Vdom.Attr.on_mousemove_js_of_ocaml on_pointer_move
              ; Vdom.Attr.on_mousedown_js_of_ocaml (fun (_ : Dom_html.mouseEvent Js.t) ->
                  destroy)
              ; Vdom.Attr.string_property
                  "d"
                  [%string
                    "M %{pointer_edge_x#Int} %{pointer_edge_top_y#Int} L \
                     %{opposite_edge_x#Int} %{opposite_edge_top_y#Int} L \
                     %{opposite_edge_x#Int} %{opposite_edge_bottom_y#Int} L \
                     %{pointer_edge_x#Int} %{pointer_edge_bottom_y#Int} z"]
              ]
            []
        ]
    ;;

    let init submenu_id elem =
      let portal =
        ref
          (Portal.create
             ~parent:(Popover_dom.find_popover_portal_root elem)
             Vdom.Node.none)
      in
      let closest_gap = ref None in
      let idle_timeout = ref None in
      let cancel_idle_timeout () =
        Option.iter !idle_timeout ~f:Testable_timeout.cancel;
        idle_timeout := None
      in
      let destroy () =
        cancel_idle_timeout ();
        closest_gap := None;
        portal := Portal.apply_patch !portal Vdom.Node.none
      in
      let arm_idle_timeout () =
        cancel_idle_timeout ();
        idle_timeout := Some (Testable_timeout.set_timeout idle_timeout_span ~f:destroy)
      in
      let gap_to_submenu ~(event : Dom_html.mouseEvent Js.t) ~submenu =
        let client_rect = submenu##getBoundingClientRect in
        horizontal_gap_to_submenu
          ~pointer_x:(num_to_int event##.clientX)
          ~submenu_left:(num_to_int client_rect##.left)
          ~submenu_right:(num_to_int client_rect##.right)
      in
      let on_pointer_move (event : Dom_html.mouseEvent Js.t) =
        Vdom.Effect.of_thunk (fun () ->
          Js.Opt.case
            (Dom_html.document##getElementById (Js.string submenu_id))
            (fun () -> destroy ())
            (fun submenu ->
              let gap = gap_to_submenu ~event ~submenu in
              let reversed =
                match !closest_gap with
                | Some closest -> gap - closest > reversal_threshold_px
                | None -> false
              in
              closest_gap
              := Some
                   (match !closest_gap with
                    | Some closest -> Int.min closest gap
                    | None -> gap);
              if reversed then destroy () else arm_idle_timeout ()))
      in
      let mouse_move_handler =
        Dom_html.addEventListener
          elem
          Dom_html.Event.mousemove
          (Dom.handler (fun event ->
             Js.Opt.case
               (Dom_html.document##getElementById (Js.string submenu_id))
               (fun () -> destroy ())
               (fun submenu ->
                 let destroy = Vdom.Effect.of_thunk destroy in
                 portal
                 := Portal.apply_patch
                      !portal
                      (draw ~destroy ~on_pointer_move ~event ~submenu);
                 closest_gap := Some (gap_to_submenu ~event ~submenu);
                 cancel_idle_timeout ());
             Js.bool true))
          (Js.bool false)
      in
      { State.submenu_id; portal; mouse_move_handler; idle_timeout }
    ;;

    let on_mount = `Do_nothing
    let update ~old_input:_ ~new_input (state : State.t) _ = state.submenu_id <- new_input

    let destroy _ { State.portal; mouse_move_handler; idle_timeout; _ } _ =
      Dom_html.removeEventListener mouse_move_handler;
      Option.iter !idle_timeout ~f:Testable_timeout.cancel;
      Portal.destroy !portal
    ;;
  end

  include Vdom.Attr.Hooks.Make_js_of_ocaml (Impl)
end

let attr ~submenu_id =
  Vdom.Attr.create_hook "skyline-context-menu-safe-triangle" (Hook.create submenu_id)
;;
