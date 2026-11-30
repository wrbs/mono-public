open! Core
open! Private_skyline_prelude
open Js_of_ocaml
module Button = Skyline_button_v2

module Direction = struct
  type t =
    | Above
    | Below
    | Left
    | Right
  [@@deriving enumerate, to_string, sexp, equal]
end

module Placement = struct
  type t =
    | Auto
    | Fixed of Direction.t
  [@@deriving sexp, equal]
end

module Stage = struct
  type t =
    | Idle
    | Confirming
    | Succeeded
  [@@deriving enumerate, to_string, sexp, equal]
end

let surface_border_px = 1.

module Spacing = struct
  type t =
    { gap_px : float
    ; surface_padding_px : float
    }

  let of_size : Skyline_size.t -> t = function
    | `Xs -> { gap_px = 4.; surface_padding_px = 5. }
    | `Sm -> { gap_px = 5.; surface_padding_px = 6. }
    | `Md -> { gap_px = 6.; surface_padding_px = 7. }
    | `Lg -> { gap_px = 7.; surface_padding_px = 8. }
  ;;

  let surface_inset_px t = t.surface_padding_px +. surface_border_px
  let surface_adjacent_inset_px t = surface_inset_px t +. t.gap_px
end

module Auto_placement = struct
  let preference_order = Direction.[ Below; Above; Right; Left ]

  (* Every button reserves room for all four labels, so the confirm button has the same
     dimensions as the anchor. *)
  let space_needed spacing length =
    length +. spacing.Spacing.gap_px +. Spacing.surface_inset_px spacing
  ;;

  (* [Dom_html.window]'s dimensions are typed as [int], which the wasm backend rejects at
     runtime because they arrive as JS numbers. *)
  let viewport () =
    let window
      : < innerHeight : Js.number Js.t Js.readonly_prop
        ; innerWidth : Js.number Js.t Js.readonly_prop >
          Js.t
      =
      Js.Unsafe.coerce Dom_html.window
    in
    ~width:(Js.to_float window##.innerWidth), ~height:(Js.to_float window##.innerHeight)
  ;;

  (* Resolved from the click event rather than from a size hook so that we pay for one
     [getBoundingClientRect] per click, instead of observing the anchor for the lifetime
     of every confirm button on the page. *)
  let resolve spacing (event : Dom_html.mouseEvent Js.t) =
    match Js.Opt.to_option event##.currentTarget with
    | None -> Direction.Below
    | Some anchor ->
      let anchor = anchor##getBoundingClientRect in
      let top = Js.to_float anchor##.top in
      let left = Js.to_float anchor##.left in
      let bottom = Js.to_float anchor##.bottom in
      let right = Js.to_float anchor##.right in
      let width = Js.to_float anchor##.width in
      let height = Js.to_float anchor##.height in
      let ~width:viewport_width, ~height:viewport_height = viewport () in
      let fits (direction : Direction.t) =
        match direction with
        | Below -> Float.( >= ) (viewport_height -. bottom) (space_needed spacing height)
        | Above -> Float.( >= ) top (space_needed spacing height)
        | Right -> Float.( >= ) (viewport_width -. right) (space_needed spacing width)
        | Left -> Float.( >= ) left (space_needed spacing width)
      in
      (* If nothing fits, fall back to the most preferred direction. *)
      List.find preference_order ~f:fits |> Option.value ~default:Direction.Below
  ;;
end

module Style = struct
  include
    [%css
    stylesheet
      {|
        @keyframes skyline-confirm-button-breathe {
          0%,
          100% {
            filter: brightness(0.9);
          }
          50% {
            filter: brightness(1.25);
          }
        }

        @keyframes skyline-confirm-button-in-from-top {
          from {
            opacity: 0;
            transform: translateY(-8px);
          }
          to {
            opacity: 1;
            transform: none;
          }
        }
        @keyframes skyline-confirm-button-in-from-bottom {
          from {
            opacity: 0;
            transform: translateY(8px);
          }
          to {
            opacity: 1;
            transform: none;
          }
        }
        @keyframes skyline-confirm-button-in-from-left {
          from {
            opacity: 0;
            transform: translateX(-8px);
          }
          to {
            opacity: 1;
            transform: none;
          }
        }
        @keyframes skyline-confirm-button-in-from-right {
          from {
            opacity: 0;
            transform: translateX(8px);
          }
          to {
            opacity: 1;
            transform: none;
          }
        }

        .wrapper {
          display: inline-flex;
          flex: none;
        }

        /* The underlying anchor keeps its layout box and remains available to CSS anchor
           positioning while the top-layer cancel button covers it. */
        .anchor-hidden {
          opacity: 0;
          pointer-events: none;
          transition: none;
        }

        /* The surface and both live buttons are one top-layer element. Its cancel button
           is positioned directly over the normal-layout anchor. */
        .surface {
          position: fixed;
          position-visibility: always;
          inset: auto;
          box-sizing: border-box;
          display: flex;
          align-items: flex-start;
          background-color: %{Colors.Css_values.Background.one};
          border-width: #{`Px_float surface_border_px#Css_gen.Length};
          border-style: solid;
          border-color: %{Colors.Css_values.Border.default};
        }

        /* Every stage's label is laid into the same grid cell, so the anchor is as wide
           as the widest of them and its box never changes between stages. Only the
           current stage's label is visible; the others are holding the width open. The
           cancel button therefore looks like it appeared directly on top of the original
           button, rather than the original button resizing under it.

           [gap: inherit] carries the button's own icon-to-text spacing, which varies by
           size, down to the layer that actually needs it. */
        .label-stack {
          display: grid;
          align-items: center;
          justify-items: center;
          gap: inherit;
        }

        .label-layer {
          grid-area: 1 / 1;
          display: flex;
          align-items: center;
          gap: inherit;
          white-space: nowrap;
        }

        /* [visibility: hidden] rather than [display: none], which would stop the layer
           taking up space, and unlike [opacity: 0] it takes the layer out of the
           accessibility tree. */
        .label-layer-hidden {
          visibility: hidden;
        }

        /* Only the confirm button animates in; the cancel button already occupies the
           anchor's position when the surface opens. */
        .confirm-animate {
          display: flex;

          @media not (prefers-reduced-motion: reduce) {
            animation: skyline-confirm-button-in-from-top 140ms ease-out;

            .direction-below & {
              animation-name: skyline-confirm-button-in-from-top;
            }

            .direction-above & {
              animation-name: skyline-confirm-button-in-from-bottom;
            }
            .direction-left & {
              animation-name: skyline-confirm-button-in-from-right;
            }
            .direction-right & {
              animation-name: skyline-confirm-button-in-from-left;
            }
          }
        }

        .confirm-pulse {
          @media not (prefers-reduced-motion: reduce) {
            animation: skyline-confirm-button-breathe 1.45s ease-in-out infinite;
          }
        }
      |}]

  let spacing_attr (spacing : Spacing.t) =
    {%css|
      gap: #{`Px_float spacing.gap_px#Css_gen.Length};
      padding: #{`Px_float spacing.surface_padding_px#Css_gen.Length};
    |}
  ;;

  let direction_attr spacing (direction : Direction.t) =
    let surface_inset = `Px_float (Spacing.surface_inset_px spacing) in
    let surface_adjacent_inset = `Px_float (Spacing.surface_adjacent_inset_px spacing) in
    match direction with
    | Below ->
      {%css|
        top: calc(anchor(top) - #{surface_inset#Css_gen.Length});
        left: calc(anchor(left) - #{surface_inset#Css_gen.Length});
        flex-direction: column;
      |}
    | Above ->
      {%css|
        top: calc(
          anchor(top) -
          anchor-size(height) -
          #{surface_adjacent_inset#Css_gen.Length}
        );
        left: calc(anchor(left) - #{surface_inset#Css_gen.Length});
        flex-direction: column-reverse;
      |}
    | Right ->
      {%css|
        top: calc(anchor(top) - #{surface_inset#Css_gen.Length});
        left: calc(anchor(left) - #{surface_inset#Css_gen.Length});
        flex-direction: row;
      |}
    | Left ->
      {%css|
        top: calc(anchor(top) - #{surface_inset#Css_gen.Length});
        left: calc(
          anchor(left) -
          anchor-size(width) -
          #{surface_adjacent_inset#Css_gen.Length}
        );
        flex-direction: row-reverse;
      |}
  ;;

  let direction_class = function
    | Direction.Below -> direction_below
    | Above -> direction_above
    | Left -> direction_left
    | Right -> direction_right
  ;;

  let of_direction spacing (direction : Direction.t) =
    Attr.many
      [ surface
      ; spacing_attr spacing
      ; direction_attr spacing direction
      ; Classes.rounded_md
      ; Classes.shadow_lg
      ; direction_class direction
      ; (* ppx_css hashes the class names, so this is what makes the resolved direction
           legible in the DOM inspector and assertable in tests. *)
        Attr.create
          "data-skyline-confirm-button-direction"
          (Direction.to_string direction |> String.lowercase)
      ]
  ;;

  (* Every stage renders every label, so which stage the button is on is otherwise
     invisible in the DOM: the difference is a [visibility] rule behind a hashed class
     name. This is what makes the stage legible in the DOM inspector and assertable in
     tests. *)
  let data_stage (stage : Stage.t) =
    Attr.create
      "data-skyline-confirm-button-stage"
      (Stage.to_string stage |> String.lowercase)
  ;;
end

module State = struct
  type t =
    { stage : Stage.t
    ; set_stage : Stage.t -> unit Effect.t
    ; peek_stage : Stage.t Bonsai.Computation_status.t Effect.t
    ; resolved_direction : Direction.t
    ; set_resolved_direction : Direction.t -> unit Effect.t
    ; anchor_name : string
    }

  let stage t = t.stage
  let reset t = t.set_stage Stage.Idle

  let confirm t on_confirm =
    match%bind.Effect t.peek_stage with
    | Bonsai.Computation_status.Active Confirming ->
      (* The stage moves to [Succeeded] before [on_confirm] runs, so that a long-running
         effect doesn't leave the button armed while it's in flight. *)
      let%bind.Effect () = t.set_stage Succeeded in
      on_confirm
    | Active (Idle | Succeeded) | Inactive -> Effect.Ignore
  ;;

  let component ?state (local_ graph) =
    Bonsai_web_toplayer.Expert.ensure_global_toplayer_root_mounted ();
    let stage, set_stage =
      match state with
      | Some (stage, set_stage) -> stage, set_stage
      | None -> Bonsai.state Stage.Idle graph
    in
    let peek_stage = Bonsai.peek stage graph in
    let resolved_direction, set_resolved_direction = Bonsai.state Direction.Below graph in
    let path_id = Bonsai.path_id graph in
    let%arr stage
    and set_stage
    and peek_stage
    and resolved_direction
    and set_resolved_direction
    and path_id in
    { stage
    ; set_stage
    ; peek_stage
    ; resolved_direction
    ; set_resolved_direction
    ; anchor_name = "--skyline-confirm-button-" ^ path_id
    }
  ;;
end

module Label_kind = struct
  type t =
    | Init
    | Cancel
    | Confirm
    | Success
  [@@deriving equal]
end

let view
  ?test_selector
  ?confirm_test_selector
  ?(attrs = [])
  ?(cancel_label = [ Vdom.Node.text "Cancel" ])
  ?(confirm_label = [ Vdom.Node.text "Confirm" ])
  ?disabled
  ?intent
  ?(placement = Placement.Auto)
  ?(reset_on_success_click = true)
  ?(size = `Sm)
  ?(success_label = [ Vdom.Node.text "Done" ])
  ?variant
  ~on_confirm
  ~state
  children
  : Vdom.Node.t
  =
  let spacing = Spacing.of_size size in
  let button_label showing =
    let layer label contents =
      let hidden =
        if Label_kind.equal label showing then Attr.empty else Style.label_layer_hidden
      in
      {%html|
        <span %{Style.label_layer} %{hidden}>
          *{contents}
        </span>
      |}
    in
    {%html|
      <span %{Style.label_stack}>
        %{layer Init children} %{layer Cancel cancel_label}
        %{layer Confirm confirm_label}#{" "}
        %{layer Success (Button.Icon.view ~icon:Lucide.check () :: success_label)}
      </span>
    |}
  in
  let { State.stage
      ; set_stage
      ; resolved_direction
      ; set_resolved_direction
      ; anchor_name
      ; _
      }
    =
    state
  in
  let anchor_name_attr =
    Attr.style (Css_gen.create ~field:"anchor-name" ~value:anchor_name)
  in
  let anchor =
    match stage with
    | Idle ->
      (* [Skyline_button_v2.view]'s [on_click] doesn't get the click event, so the
         direction is resolved by a separate handler on the same click. Both effects are
         applied before the next render, so the surface opens in the resolved direction. *)
      let resolve_direction =
        match placement with
        | Fixed (_ : Direction.t) -> Attr.empty
        | Auto ->
          Attr.on_click_js_of_ocaml (fun event ->
            set_resolved_direction (Auto_placement.resolve spacing event))
      in
      Button.view
        ?test_selector
        ?disabled
        ~size
        ?intent
        ?variant
        ~attrs:[ resolve_direction; anchor_name_attr ]
        [ button_label Init ]
        ~on_click:(set_stage Confirming)
    | Confirming ->
      let popover_attr =
        let direction =
          match placement with
          | Fixed direction -> direction
          | Auto -> resolved_direction
        in
        let popover_attrs =
          [ Bonsai_web_toplayer.Expert.focus_popover_on_open
          ; Style.of_direction spacing direction
          ; Attr.style (Css_gen.create ~field:"position-anchor" ~value:anchor_name)
          ]
        in
        let popover_content =
          let cancel_button =
            Button.view
              ?test_selector
              ~size
              ~intent:`Secondary
              ~variant:Filled
              ~attrs:[ Vdom.Attr.autofocus true ]
              [ button_label Cancel ]
              ~on_click:(State.reset state)
          in
          let confirm_button =
            Button.view
              ?test_selector:confirm_test_selector
              ?disabled
              ~size
              ~intent:`Primary
              ~variant:Filled
              ~attrs:[ Style.confirm_pulse ]
              [ button_label Confirm ]
              ~on_click:(State.confirm state on_confirm)
          in
          {%html|
            <>
              %{cancel_button}
              <div %{Style.confirm_animate}>%{confirm_button}</div>
            </>
          |}
        in
        Bonsai_web_toplayer.vdom_popover_css ~popover_attrs popover_content
      in
      Button.view
        ?disabled
        ~size
        ?intent
        ?variant
        ~attrs:
          [ Style.anchor_hidden
          ; Attr.create "inert" ""
          ; Attr.create "aria-hidden" "true"
          ; anchor_name_attr
          ; popover_attr
          ]
        [ button_label Init ]
        ~on_click:Effect.Ignore
    | Succeeded ->
      Button.view
        ?test_selector
        ~disabled:((not reset_on_success_click) || Option.value disabled ~default:false)
        ~size
        ~intent:`Success
        ~variant:Outlined
        ~attrs:[ anchor_name_attr ]
        [ button_label Success ]
        ~on_click:(State.reset state)
  in
  {%html|
    <span
      %{Style.wrapper}
      *{attrs}
      %{Classes.data_skyline_component "confirm-button"}
      %{Style.data_stage stage}
    >
      %{anchor}
    </span>
  |}
;;

module For_docs = struct
  let ml_filepath = [%here].pos_fname
end
