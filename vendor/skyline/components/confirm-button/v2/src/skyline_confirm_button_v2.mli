[@@@alert
  skyline_beta
    {|
This component is currently in a beta phase. Its styling may change in breaking ways.
If you're interested in using this component please reach out to Skyline devs.
We appreciate your enthusiasm. Thanks.
|}]

open! Core
open! Bonsai_web

(** A button whose action is guarded by an inline confirmation step.

    Clicking the button turns it into a cancel button in place, and floats a pulsing
    confirm button beside it, with a surface enclosing the two. Confirming runs the action
    and leaves the button in a success state; by default, clicking that state resets it.
    Cancelling returns the button to its original state.

    Prefer this over [Skyline_confirm_dialog_v2] for actions that are worth a moment's
    thought but not worth interrupting the page for, and over the bare
    [Skyline_confirm_guard_v1] when you want an explicit cancel rather than a confirmation
    window that expires on its own.

    {b Layout behavior}

    The button renders inline (inline-flex), and reserves the width of the widest idle,
    cancel, confirm, or success label. Its box therefore does not change between stages.

    While confirming, a top-layer surface contains a cancel button aligned exactly over
    the normal-layout button and a confirm button beside it. The surface does not disturb
    surrounding layout and is not clipped or covered by ordinary document content.

    {b Example}

    {[
      let state = Skyline_confirm_button_v2.State.component graph in
      let%arr state in
      Skyline_confirm_button_v2.view
        ~confirm_label
        ~success_label
        ~on_confirm:release
        ~state
        [ Vdom.Node.text "Release feature" ]
        graph
    ]} *)

(** The side of the button that the confirm button appears on. *)
module Direction : sig
  type t =
    | Above
    | Below
    | Left
    | Right
  [@@deriving enumerate, to_string, sexp, equal]
end

module Placement : sig
  (** - [Auto]: measure the button against the viewport when it is clicked, and use the
        first direction with room for the confirmation, preferring [Below], then [Above],
        then [Right], then [Left].
      - [Fixed direction]: always use [direction], even if the confirmation ends up partly
        offscreen. *)
  type t =
    | Auto
    | Fixed of Direction.t
  [@@deriving sexp, equal]
end

(** Which step of the confirmation the button is showing.

    - [Idle]: the button shows its own label and is waiting to be clicked.
    - [Confirming]: the button shows [cancel_label] and the confirm button is up.
    - [Succeeded]: the action has run and the button shows [success_label]. Clicking
      returns it to [Idle] when [?reset_on_success_click] is enabled. *)
module Stage : sig
  type t =
    | Idle
    | Confirming
    | Succeeded
  [@@deriving enumerate, to_string, sexp, equal]
end

module State : sig
  (** Owns the confirmation state and the behavior that needs [graph]: which step the
      button is on and which direction the confirmation opened in.

      A [State.t] must not be shared between buttons. *)
  type t

  (** - [?state] - supply external [(stage, set_stage)] state to drive the button from the
        outside, e.g. to send it back to [Idle] when an action fails after the fact. If
        omitted, internal state is created, starting at [Idle]. *)
  val component
    :  ?state:Stage.t Bonsai.t * (Stage.t -> unit Effect.t) Bonsai.t
    -> Bonsai.graph @ local
    -> t Bonsai.t

  val stage : t -> Stage.t

  (** Return the button to [Idle], closing the confirmation without running the action. *)
  val reset : t -> unit Effect.t
end

(** [view] creates a confirm button.

    - [?test_selector] - test selector for the button itself, in all three stages
    - [?confirm_test_selector] - test selector for the confirm button
    - [?attrs] - additional Vdom attributes, applied to the element wrapping the button
    - [?cancel_label] - contents of the button while confirming (default ["Cancel"]). The
      button reserves room for this even while idle; see the layout note above.
    - [?confirm_label] - contents of the confirm button (default ["Confirm"])
    - [?disabled] - whether the button is disabled, defaults to [false]
    - [?intent] - color intent for the idle stage, defaults to [`Secondary]. The cancel
      button is always [`Secondary], the confirm button is always [`Primary], and the
      success stage is always [`Success].
    - [?placement] - where the confirm button appears, defaults to [Placement.Auto]
    - [?reset_on_success_click] - whether clicking the success state returns the button to
      [Idle], defaults to [true]. When [false], the success button is disabled and must be
      reset through [State.reset] or external state.
    - [?size] - button size and confirmation surface spacing, defaults to [`Sm]
    - [?success_label] - contents of the button after the action has run (default
      ["Done"]). It is always preceded by a check icon, and, like [cancel_label], room is
      reserved for it up front.
    - [?variant] - visual style variant for the idle stage, defaults to [Filled]. The
      cancel and confirm buttons are always [Filled], and the success stage is always
      [Outlined].
    - the positional argument is the contents of the button while idle
    - [~on_confirm] - the action, run when the confirm button is clicked
    - [~state] - the [State.t] for this button.

    Clicking outside or pressing Escape does not dismiss an armed button; only Cancel and
    Confirm do. *)
val view
  :  ?test_selector:Test_selector.t
  -> ?confirm_test_selector:Test_selector.t
  -> ?attrs:Vdom.Attr.t list
  -> ?cancel_label:Vdom.Node.t list
  -> ?confirm_label:Vdom.Node.t list
  -> ?disabled:bool
  -> ?intent:Skyline_intent.t
  -> ?placement:Placement.t
  -> ?reset_on_success_click:bool
  -> ?size:Skyline_size.t
  -> ?success_label:Vdom.Node.t list
  -> ?variant:Skyline_button_v2.Variant.t
  -> on_confirm:unit Effect.t
  -> state:State.t
  -> Vdom.Node.t list
  -> Vdom.Node.t

module For_docs : sig
  val ml_filepath : string
end
