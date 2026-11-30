open! Core
open! Private_skyline_prelude

module State = struct
  type t =
    { text : string
    ; wrap : bool
    ; set_wrap : bool -> unit Effect.t
    ; copy_button : Skyline_button_v2.Copy.State.t
    }

  let create ?wrap_state ~text (graph @ local) =
    let wrap, set_wrap =
      match wrap_state with
      | Some state -> state
      | None -> Bonsai.state false graph
    in
    let copy_button = Skyline_button_v2.Copy.State.component ~text graph in
    let%arr text and wrap and set_wrap and copy_button in
    { text; wrap; set_wrap; copy_button }
  ;;

  let text t = t.text
  let wrap t = t.wrap
  let set_wrap t wrap = t.set_wrap wrap
  let copy_button t = t.copy_button
end

module Style = struct
  include
    [%css
    stylesheet
      {|
        .container {
          position: relative;
          display: flex;
          flex-direction: column;

          box-sizing: content-box;

          border: 1px solid %{Colors.Css_values.Border.default};
          border-radius: 4px;

          /* [Background.code] is too light in darkmode.  */
          background-color: %{Colors.Css_values.Background.secondary_alt};
        }

        .actions {
          position: absolute;
          display: flex;
          flex-direction: row;

          top: 4px;
          right: 4px;
          border-radius: 4px;
          background-color: %{Colors.Css_values.Background.one};
          opacity: 0;
        }

        .container:hover .actions {
          opacity: 0.75;

          &:hover {
            opacity: 1;
          }
        }
      |}]

  let text_container =
    {%css|
      width: 100%;
      height: 100%;
      display: flex;
      flex-direction: column;

      overflow: auto;
    |}
  ;;

  let text ~(size : Skyline_size.t) =
    let size_class =
      match size with
      | `Xs -> Classes.text_2xs
      | `Sm -> Classes.text_xs
      | `Md -> Classes.text_sm
      | `Lg -> Classes.text_base
    in
    Attr.many
      [ Classes.font_monospace
      ; size_class
      ; {%css|color: %{Colors.Css_values.Text.default};|}
      ]
  ;;

  let of_wrap = function
    | true -> {%css|white-space: pre-wrap;|}
    | false -> {%css|white-space: pre;|}
  ;;

  let of_size (size : Skyline_size.t) =
    let padding =
      match size with
      | `Xs | `Sm -> `Px 4
      | `Md -> `Px 6
      | `Lg -> `Px 8
    in
    {%css|
      padding: #{padding#Css_gen.Length};
      /* Ensure there is always room for the floating action buttons. */
      min-height: 32px;
    |}
  ;;
end

let view
  ?test_selector
  ?wrap_button_test_selector
  ?copy_button_test_selector
  ?(attrs = [])
  ?(size = `Sm)
  ~(state : State.t)
  ()
  =
  let wrap = State.wrap state in
  let wrap_button =
    {%html|
      <Skyline_button_v2.view
        ?test_selector:%{wrap_button_test_selector}
        %{Vdom.Attr.create "aria-pressed" (Bool.to_string wrap)}
        ~slim:%{true}
        ~variant:%{Skyline_button_v2.Variant.Ghost}
        ~size
        ~tooltip:%{if wrap then "Don't wrap lines" else "Wrap lines"}
        ~on_click:%{State.set_wrap state (not wrap)}
      >
        <Skyline_button_v2.Icon.view ~icon:%{Lucide.text_wrap} />
      </>
    |}
  in
  let copy_button =
    {%html|
      <Skyline_button_v2.Copy.view
        ?test_selector:%{copy_button_test_selector}
        ~slim:%{true}
        ~variant:%{Skyline_button_v2.Variant.Ghost}
        ~size
        ~tooltip:%{"Copy logs"}
        ~state:%{State.copy_button state}
      >
        <Skyline_button_v2.Icon.view ~icon:%{Lucide.copy} />
      </>
    |}
  in
  {%html|
    <div
      %{Classes.data_skyline_component "log-output"}
      %{Style.container}
      %{Style.text ~size}
      %{Style.of_wrap wrap}
      %{Style.of_size size}
      *{attrs}
    >
      <div %{Test_selector.attr_of_opt test_selector} %{Style.text_container}>
        #{State.text state}
      </div>
      <div %{Style.actions}>
        %{wrap_button} %{copy_button}
      </div>
    </div>
  |}
;;

module For_docs = struct
  let ml_filepath = [%here].pos_fname
end
