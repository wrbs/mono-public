open! Core
open! Bonsai_web

(** Display text logs in a fixed-width font.

    The log output box renders its text in a scrollable, code-styled container with
    controls for copying the text and toggling line wrapping, which appear when hovering
    the container.

    {b Layout behavior}

    Renders a block-level element that fills the width of its container and grows with its
    content. To bound it, pass a sizing attr. Sizes apply to the text area itself (the
    border and padding sit outside it), so [lh] units count lines:
    [{%css|max-height: 5lh;|}] shows exactly five lines.

    {b Example}

    {[
      let logs = Skyline_log_output_v2.State.create ~text:log_text graph in
      let%arr logs in
      {%html|<Skyline_log_output_v2.view ~state:%{logs} />|}
    ]} *)

module State : sig
  type t

  (** [create] sets up the line-wrapping toggle and the state backing the copy button.

      - [?wrap_state] controls whether the text is wrapped or not.
      - [text] - the logs to display. *)
  val create
    :  ?wrap_state:bool Bonsai.t * (bool -> unit Effect.t) Bonsai.t
    -> text:string Bonsai.t
    -> Bonsai.graph @ local
    -> t Bonsai.t
end

(** [view] renders the logs in a monospace, code-styled box, with hover-revealed buttons
    for copying the text and toggling line wrapping.

    - [?test_selector] attaches an attribute to the text container for testing
    - [?wrap_button_test_selector], [?copy_button_test_selector] attach attributes to the
      wrap/copy buttons for testing
    - [?attrs] extra attributes applied to the outermost container. Use these to bound the
      box's height (see "Layout behavior" above).
    - [?size] controls the text and button size. (default [`Sm])
    - [state] the state created via [State.create]. *)
val view
  :  ?test_selector:Test_selector.t
  -> ?wrap_button_test_selector:Test_selector.t
  -> ?copy_button_test_selector:Test_selector.t
  -> ?attrs:Vdom.Attr.t list
  -> ?size:Skyline_size.t
  -> state:State.t
  -> unit
  -> Vdom.Node.t

module For_docs : sig
  val ml_filepath : string
end
