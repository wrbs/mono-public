open! Core
open! Private_skyline_prelude
module Toplayer = Bonsai_web_toplayer
module Js = Js_of_ocaml.Js

let popover_attrs =
  [ [%css
      {|
        display: grid;
        grid-auto-flow: row;
        padding: 0;
        border: none;
        background: none;
      |}]
  ]
;;

let anchor_data_attr = "data-combobox-input-anchor"

let target_is_inside_anchor ~anchor_id ~target =
  let selector = Js.string [%string "[%{anchor_data_attr}=\"%{anchor_id}\"]"] in
  match Js.Opt.to_option target with
  | None -> false
  | Some element -> Js.Opt.test (element##closest selector)
;;

let component ~is_open ~close (local_ graph) =
  (* [Bonsai_web_toplayer.Popover.*] does this too: mounting the toplayer root early
     avoids an expensive whole-document style recalculation when the first popover opens. *)
  Toplayer.Expert.ensure_global_toplayer_root_mounted ();
  let anchor_id = Bonsai.path_id graph in
  let close_on_click_outside =
    let%arr anchor_id and is_open in
    match is_open with
    | false -> Toplayer.Close_on_click_outside.No
    | true ->
      Toplayer.Close_on_click_outside.Custom
        (fun ~target ->
          let inside_popover =
            Toplayer.Close_on_click_outside.is_target_inside_a_popover ~target
          in
          let inside_anchor = target_is_inside_anchor ~anchor_id ~target in
          if inside_popover || inside_anchor then `Don't_close else `Close)
  in
  let autoclose =
    (* NB: there is a core assumption we're semi-violating here: [Toplayer.Autoclose]
       thinks in terms of the [click] event (which is a [pointerdown]/[pointerup] pair),
       but our popover is opened via [pointerdown], so this messes with the expected
       lifecycle of a click somewhat. *)
    Toplayer.Autoclose.create
      ~close
      ~close_on_click_outside
      ~close_on_right_click_outside:close_on_click_outside
      ~close_on_esc:is_open
      graph
  in
  let%arr autoclose and anchor_id and is_open in
  fun ~contents ->
    let popover_anchor_attr =
      match is_open with
      | false -> Attr.empty
      | true ->
        Toplayer.vdom_popover
          ~popover_attrs
          ~position:Toplayer.Position.Bottom
          ~alignment:Toplayer.Alignment.Start
          ~match_anchor_side_length:Toplayer.Match_anchor_side.Match_exactly
          ~overflow_auto_wrapper:false
          contents
    in
    Attr.many
      [ (* We need to make sure the autoclose attr is in the DOM even when the popover is
           not rendered so that it can detect [pointerdown] events that happen before the
           popover is opened. If we were to put this attr on the popover, then here's what
           would happen in a [click] event:
           1. mousedown: popover is opened and mounted
           2. mouseup: [click] event fires, popover autoclose logic runs and closes the
              popover

           [Toplayer.Autoclose] has special logic to ignore the [click] event if mousedown
           happened within its root, so that's what we're taking advantage of here. It
           doesn't actually matter _where_ we attach this [autoclose] attr, it just needs
           to be already mounted before the [mousedown] happens. *)
        (autoclose :> Vdom.Attr.t)
      ; popover_anchor_attr
      ; Attr.create anchor_data_attr anchor_id
      ]
;;
