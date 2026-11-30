open! Core
open! Private_skyline_prelude

module State = struct
  module Action = struct
    type t =
      | Prepend of Error.t
      | Clear
  end

  type t =
    { errors : Error.t list
    ; inject : Action.t -> unit Effect.t
    ; copy_button : Skyline_button_v2.Copy.State.t
    }

  let create (graph @ local) =
    let errors, inject =
      Bonsai.state_machine
        graph
        ~default_model:[]
        ~apply_action:(fun (_ : _ Bonsai.Apply_action_context.t) model -> function
        | Action.Prepend error -> error :: model
        | Clear -> [])
    in
    (* Copy all errors, sexp formatted. *)
    let copy_button =
      let text =
        let%arr errors in
        [%sexp (errors : Error.t list)] |> Sexp.to_string_hum
      in
      Skyline_button_v2.Copy.State.component ~text graph
    in
    let%arr errors and inject and copy_button in
    { errors; inject; copy_button }
  ;;

  let errors t = t.errors
  let collect t error = t.inject (Prepend error)

  let handle t effect =
    match%bind.Effect effect with
    | Ok () -> Effect.return ()
    | Error error -> collect t error
  ;;

  let clear t = t.inject Clear
end

let button_size : Skyline_size.t -> Skyline_size.t = function
  | `Xs | `Sm -> `Xs
  | `Md -> `Sm
  | `Lg -> `Md
;;

let view
  ?test_selector
  ?copy_button_test_selector
  ?clear_button_test_selector
  ?(attrs = [])
  ?(size = `Sm)
  ~(state : State.t)
  ()
  =
  match state.errors with
  | [] -> Vdom.Node.none
  | error :: more_errors ->
    let message =
      let error = Error.to_string_hum error in
      match List.length more_errors with
      | 0 -> error
      | num -> [%string "%{error} + %{num#Int} more"]
    in
    {%html|
      <Skyline_banner_v2.view ?test_selector ~size ~intent:%{`Danger} *{attrs}>
        <Skyline_banner_v2.Header.text>
          <Skyline_banner_v2.Header.icon ~icon:%{Lucide.circle_alert} />
          <Skyline_text_v2.view ~size:%{size :> Skyline_text_v2.Size.t}>
            #{message}
          </>
          <Skyline_banner_v2.Header.spacer />
          <Skyline_button_v2.Copy.view
            ?test_selector:%{copy_button_test_selector}
            ~size:%{button_size size}
            ~variant:%{Skyline_button_v2.Variant.Ghost}
            ~intent:%{`Danger}
            ~state:%{state.copy_button}
          >
            Copy
          </>
          <Skyline_button_v2.view
            ?test_selector:%{clear_button_test_selector}
            ~size:%{button_size size}
            ~variant:%{Skyline_button_v2.Variant.Ghost}
            ~intent:%{`Danger}
            ~on_click:%{State.clear state}
          >
            Clear
          </>
        </>
      </>
    |}
;;

module For_docs = struct
  let ml_filepath = [%here].pos_fname
end
