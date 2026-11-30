open! Core
open Virtual_dom
open Bonsai_web_toplayer_private_floating

val attr
  :  ?popover_attrs:Vdom.Attr.t list
  -> ?position:Position.t
  -> ?alignment:Alignment.t
  -> ?offset:Offset.t
  -> ?match_anchor_side_length:Match_anchor_side.t
  -> ?restore_focus_on_close:Popover_dom.Restore_focus_on_close.t
  -> ?overflow_auto_wrapper:bool
  -> ?positioning_strategy:[ `Absolute | `Fixed ]
  -> ?arrow:Vdom.Node.t
  -> Vdom.Node.t
  -> Vdom.Attr.t

(** Like [attr], but applies no automatic positioning. Callers should supply custom
    positioning styles via [popover_attrs]. *)
val attr_css
  :  popover_attrs:Vdom.Attr.t list
  -> ?restore_focus_on_close:Popover_dom.Restore_focus_on_close.t
  -> Vdom.Node.t
  -> Vdom.Attr.t

val custom
  :  ?popover_attrs:Vdom.Attr.t list
  -> ?restore_focus_on_close:Popover_dom.Restore_focus_on_close.t
  -> ?overflow_auto_wrapper:bool
  -> ?arrow:Vdom.Node.t
  -> popover_content:Vdom.Node.t
  -> unit
  -> Vdom.Node.t

module For_testing_popover_hook : sig
  module Positioning : sig
    type t =
      | Floating of
          { position : Position.t
          ; alignment : Alignment.t
          ; offset : Offset.t
          ; match_anchor_side_length : Match_anchor_side.t option
          ; strategy : [ `Absolute | `Fixed ]
          }
      | Css
    [@@deriving equal, sexp_of]
  end

  type for_one =
    { content : Vdom.Node.t
    ; popover_attrs : Vdom.Attr.t list
    ; arrow : Vdom.Node.t option
    ; restore_focus_on_close : Popover_dom.Restore_focus_on_close.t
    ; overflow_auto_wrapper : bool
    ; positioning : Positioning.t
    }
  [@@deriving sexp_of]

  type t = for_one list [@@deriving sexp_of]

  val type_id : t Type_equal.Id.t
  val hook_name : string
end

module For_testing_bonsai_web_toplayer : sig
  val wrap_anchored_popover
    :  position:Position.t
    -> alignment:Alignment.t
    -> offset:Offset.t
    -> match_anchor_side_length:Match_anchor_side.t option
    -> restore_focus_on_close:Popover_dom.Restore_focus_on_close.t
    -> overflow_auto_wrapper:bool
    -> content:Vdom.Node.t
    -> popover_attrs:Vdom.Attr.t list
    -> arrow:Vdom.Node.t option
    -> anchor:Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t
    -> Vdom.Node.t
end
