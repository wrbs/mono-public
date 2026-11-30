open! Core
open! Bonsai_web

(** An inline error collector and error banner.

    [Errors] collects [Error.t]s produced by an app — typically from effects that might
    fail, like RPC dispatches or input validation — and renders them as a [`Danger] banner
    with copy and clear controls.

    {b Layout behavior}

    Renders a block-level banner that fills the width of its container, or no content at
    all when the collection is empty.

    {b Example}

    {[
      let errors = Skyline_errors_v2.State.create graph in
      let save =
        let%arr errors and dispatch_save in
        Skyline_errors_v2.State.handle errors dispatch_save
      in
      let%arr errors and save in
      {%html|
        <div>
          <Skyline_errors_v2.view ~state:%{errors} />
          <Skyline.Button.view ~on_click:%{save}>Save</>
        </div>
      |}
    ]} *)

(** The error collector for collecting arbitrary errors. *)
module State : sig
  type t

  val create : Bonsai.graph @ local -> t Bonsai.t
  val errors : t -> Error.t list

  (** [collect t error] adds [error] to the collection. *)
  val collect : t -> Error.t -> unit Effect.t

  (** [handle t effect] wraps [effect] and collects the error if it fails. *)
  val handle : t -> unit Or_error.t Effect.t -> unit Effect.t

  (** [clear t] removes all errors from the collection. *)
  val clear : t -> unit Effect.t
end

(** [view] renders the current errors as a banner showing the most recent error (plus a "+
    N more" suffix when there are several), with buttons to copy all collected errors to
    the clipboard and to clear the collection. Renders no content when there are no
    errors.

    - [?attrs] extra attributes applied to the banner container
    - [?size] controls padding, text, icon, and button size
    - [state] the [State.t] containing the collected errors *)
val view
  :  ?test_selector:Test_selector.t
  -> ?copy_button_test_selector:Test_selector.t
  -> ?clear_button_test_selector:Test_selector.t
  -> ?attrs:Vdom.Attr.t list
  -> ?size:Skyline_size.t
  -> state:State.t
  -> unit
  -> Vdom.Node.t

module For_docs : sig
  val ml_filepath : string
end
