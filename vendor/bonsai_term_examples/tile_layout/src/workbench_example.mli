open! Core
open! Bonsai_term

(** A small "workbench" app demonstrating [root] subtree selection to hide/show certain
    parts of the layout while persisting its state, a caller-provided [Focus] handle,
    non-focusable and non-resizable tiles, styled dividers, and [keyboard_fallback] event
    routing. *)
val app
  :  dimensions:Dimensions.t Bonsai.t
  -> Bonsai.graph @ local
  -> view:View.t Bonsai.t * handler:(Event.t -> Captured_or_ignored.t Effect.t) Bonsai.t

val command : Command.t
