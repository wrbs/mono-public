open! Core
open Js_of_ocaml
open! Private_skyline_prelude

module Element = struct
  type t = Dom_html.element Js.t

  let get_by_selector sel =
    Js_of_ocaml.Dom_html.document##querySelector (Js_of_ocaml.Js.string sel)
    |> Js_of_ocaml.Js.Opt.to_option
  ;;

  module Scroll_into_view_options = struct
    module Behavior = struct
      type t =
        | Smooth
        | Instant
        | Auto
      [@@deriving variants]

      let to_name t = Variants.to_name t |> String.lowercase
    end

    module Alignment = struct
      type t =
        | Start
        | Center
        | End
        | Nearest
      [@@deriving variants]

      let to_name t = Variants.to_name t |> String.lowercase
    end

    type t =
      { behavior : Behavior.t
      ; block : Alignment.t
      ; inline : Alignment.t
      }

    let default : t = { behavior = Auto; block = Start; inline = Start }

    let to_js_object t =
      let behavior = Behavior.to_name t.behavior in
      let inline = Alignment.to_name t.inline in
      let block = Alignment.to_name t.block in
      Js_of_ocaml.Js.Unsafe.inject
        (object%js
           val behavior = Js_of_ocaml.Js.string behavior
           val inline = Js_of_ocaml.Js.string inline
           val block = Js_of_ocaml.Js.string block
        end)
    ;;
  end

  let focus (t : Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t) =
    Effect.of_thunk (fun () -> t##focus)
  ;;

  let scroll_into_view
    ?(options = Scroll_into_view_options.default)
    (t : Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t)
    =
    match Am_running_how_js.am_running_how with
    | `Node_test | `Node_jsdom_test -> Effect.Ignore
    | `Browser | `Browser_test | `Browser_benchmark | `Node | `Node_benchmark ->
      let options_js = options |> Scroll_into_view_options.to_js_object in
      Effect.of_thunk (fun () ->
        Js_of_ocaml.Js.Unsafe.meth_call t "scrollIntoView" [| options_js |])
  ;;
end

module Window = struct
  (* Computed lazily and cached: whether the document is embedded cross-origin cannot
     change during its lifetime, so callers (e.g. Bonsai views) can query this on every
     render without redoing the detection. Lazy (rather than eager top-level) so that we
     don't touch [Dom_html.window] at module initialization time. *)
  let is_in_cross_origin_iframe =
    lazy
      (match Am_running_how_js.am_running_how with
       (* Tests are never embedded in a cross-origin iframe. Notably, under jsdom
          [Dom_html.window] is the node global scope (which has no [top] property), so
          running the browser detection there would incorrectly report [true]. *)
       | `Node | `Node_benchmark | `Node_test | `Node_jsdom_test -> false
       | `Browser | `Browser_test | `Browser_benchmark ->
         let window = Dom_html.window in
         let is_in_iframe = not (phys_equal window##.top window) in
         (* Origin-restricted APIs like [showPicker] compare the document's origin against
            the origin of the *top-level* document, not the immediate parent. Browsers
            only allow access to the DOM of [window.top] from documents that are
            same-origin with it, throwing a [SecurityError] otherwise, so a failed access
            means the top-level document is cross-origin (or the frame is sandboxed with
            equivalent restrictions). *)
         let can_access_top_level_document =
           match window##.top##.document with
           | (_ : Dom_html.document Js.t) -> true
           | exception (_ : exn) -> false
         in
         is_in_iframe && not can_access_top_level_document)
  ;;

  let is_in_cross_origin_iframe () = force is_in_cross_origin_iframe
end

module Event = struct
  let get_target_bounding_box (event : Dom_html.event Js.t) =
    match Js.Opt.to_option event##.currentTarget with
    | None -> ~relative_to:`Viewport, ~top:0., ~left:0., ~bottom:0., ~right:0.
    | Some target ->
      let rect = target##getBoundingClientRect in
      (* [getBoundingClientRect] is relative to the viewport. Add the page scroll offset
         to get document coordinates. *)
      let scroll_x = Js.float_of_number Dom_html.window##.scrollX in
      let scroll_y = Js.float_of_number Dom_html.window##.scrollY in
      ( ~relative_to:`Document
      , ~top:(Js.float_of_number rect##.top +. scroll_y)
      , ~left:(Js.float_of_number rect##.left +. scroll_x)
      , ~bottom:(Js.float_of_number rect##.bottom +. scroll_y)
      , ~right:(Js.float_of_number rect##.right +. scroll_x) )
  ;;
end
