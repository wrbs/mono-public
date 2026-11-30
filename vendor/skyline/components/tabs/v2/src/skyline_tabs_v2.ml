open! Core
open! Private_skyline_prelude
module Button = Skyline_button_v2

module Style = struct
  let border_bottom =
    {%css|
      /* We use inset borders so that the height of Tabs is exactly the same as Buttons. */
      box-shadow: inset 0 -1px 0 0 %{Colors.Css_values.Border.default};
    |}
  ;;

  let container size =
    let height =
      match size with
      | `Xs | `Sm -> `Px 1
      | `Md | `Lg -> `Px 2
    in
    (* Tuned by eye: slower animation at large sizes, faster at small sizes. Trying to
       achieve something feeling like "constant speed" at all sizes. *)
    let duration : Css_values.Transition_duration.t =
      match size with
      | `Xs -> `Milliseconds 70.
      | `Sm -> `Milliseconds 85.
      | `Md -> `Milliseconds 100.
      | `Lg -> `Milliseconds 120.
    in
    (* The [&::after] pseudo-element is the keyline: a single indicator under the active
       tab, positioned/animated via CSS anchor positioning. *)
    {%css|
      /* Positions the keyline relative to this container. */
      position: relative;
      /* Scopes the keyline's anchor name to this Tabs instance, so that multiple Tabs on
         the same page don't interfere with each other. */
      anchor-scope: --skyline-tabs-active-tab;

      &::after {
        content: "";
        position: absolute;
        position-anchor: --skyline-tabs-active-tab;
        left: anchor(left);
        right: anchor(right);
        bottom: 0;
        height: #{height#Css_gen.Length};
        background: %{Colors.Css_values.Border.primary};
        pointer-events: none;

        @media not (prefers-reduced-motion: reduce) {
          transition-property: left, right;
          transition-duration: #{duration#Css_values.Transition_duration};
          transition-timing-function: ease-in-out;
        }

        @supports not (anchor-name: --a) {
          display: none;
        }
      }
    |}
  ;;

  let tab_active size =
    let height =
      match size with
      | `Xs | `Sm -> `Px (-1)
      | `Md | `Lg -> `Px (-2)
    in
    {%css|
      /* The active tab anchors the sliding keyline element below. */
      anchor-name: --skyline-tabs-active-tab;

      /* Fallback for browsers without CSS anchor positioning: draw the keyline directly
         on the active tab (no slide animation). */
      @supports not (anchor-name: --a) {
        box-shadow: inset 0 #{height#Css_gen.Length} 0 0
          %{Colors.Css_values.Border.primary};
      }
    |}
  ;;
end

type 'a t =
  { value : 'a
  ; set_value : 'a -> unit Effect.t
  ; view : Vdom.Node.t
  }

module Item = struct
  let view ?test_selector ~attrs ~size ~is_selected ~is_disabled ~on_click children =
    let intent =
      match is_selected with
      | true -> `Primary
      | false -> `Secondary
    in
    let on_click =
      match is_disabled with
      | true -> Effect.Ignore
      | false -> on_click
    in
    let selected_attr =
      match is_selected with
      | true -> Some (Style.tab_active size)
      | false -> None
    in
    {%html|
      <div
        role="presentation"
        ?{selected_attr}
        css="
          /* prevent inline elements from inheriting line height and being too tall */
          line-height: 0;
        "
      >
        <Button.view
          ~type_attr:%{Button}
          css="
            /* We apply border-radius: 0 to opt out of the default rounded corners for
               hover/active/focus states. */
            border-radius: 0;
          "
          role="tab"
          %{Vdom.Attr.create "aria-selected" (Bool.to_string is_selected)}
          *{attrs}
          ?test_selector
          ~disabled:%{is_disabled}
          ~intent
          ~variant:%{Ghost}
          ~size
          ~on_click
        >
          *{children}
        </>
      </div>
    |}
  ;;
end

let view
  ?test_selectors
  ?(attrs = [])
  ?(item_attrs = Fn.const [])
  ?(size = `Sm)
  ?(is_disabled = Fn.const false)
  items
  ~equal
  ~state:(value, set_value)
  ~label
  =
  let tabs =
    Nonempty_list.to_list items
    |> List.map ~f:(fun item ->
      let test_selector =
        Option.map test_selectors ~f:(fun selectors ->
          Test_selector.Keyed.get selectors item)
      in
      let attrs = item_attrs item in
      let is_selected = equal item value in
      let is_disabled = is_disabled item in
      let on_click = set_value item in
      let item_label = label item in
      {%html|
        <Item.view ?test_selector ~attrs ~size ~is_selected ~is_disabled ~on_click>
          %{item_label}
        </>
      |})
  in
  {%html|
    <div
      role="tablist"
      *{Classes.[ flex ]}
      %{Style.border_bottom}
      %{Style.container size}
      *{attrs}
      %{Classes.data_skyline_component "tabs"}
    >
      *{tabs}
    </div>
  |}
;;

let component
  ?test_selectors
  ?attrs
  ?item_attrs
  ?size
  ?state
  ?is_disabled
  ~equal
  ~items
  ~label
  graph
  =
  let value, set_value =
    match state with
    | None -> Bonsai_kernel_selection_state.One_of_many.create ~equal items graph
    | Some state -> state
  in
  let%arr value
  and set_value
  and items
  and size = Bonsai.transpose_opt size
  and attrs = Bonsai.transpose_opt attrs
  and item_attrs = Bonsai.transpose_opt item_attrs
  and is_disabled = Bonsai.transpose_opt is_disabled
  and label in
  let view =
    view
      ?test_selectors
      ?attrs
      ?item_attrs
      ?size
      ?is_disabled
      items
      ~equal
      ~state:(value, set_value)
      ~label
  in
  { value; set_value; view }
;;

module For_docs = struct
  let ml_filepath = [%here].pos_fname
end
