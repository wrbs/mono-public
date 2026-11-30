open! Core
open! Private_skyline_prelude

type ('a, 'selection) render_selection =
  | Render : ('a -> Vdom.Node.t) -> ('a, 'a option) render_selection
  | Render_multi : ('a list -> Vdom.Node.t) -> ('a, 'a list) render_selection

let render_button_content
  (type a selection)
  ~(render_selection : (a, selection) render_selection option)
  ~placeholder
  ~(controller : (a, selection) Typeahead_controller.t)
  =
  match render_selection with
  | Some (Render render) ->
    let selected, _ = Typeahead_controller.state controller in
    (match selected with
     | Some item ->
       {%html|
        <Skyline_text_v2.view ~color:%{`Default}>
          %{render item}
        </>
       |}
     | None ->
       {%html|
        <Skyline_text_v2.view ~color:%{`Secondary}>
          #{placeholder}
        </>
       |})
  | Some (Render_multi render) ->
    let selected, _ = Typeahead_controller.state controller in
    (match selected with
     | [] ->
       {%html|
        <Skyline_text_v2.view ~color:%{`Secondary}>
          #{placeholder}
        </>
       |}
     | _ :: _ ->
       {%html|
        <Skyline_text_v2.view ~color:%{`Default}>
          %{render selected}
        </>
       |})
  | None ->
    let (T selection_mode) = Typeahead_controller.Private.selection_mode controller in
    (match selection_mode with
     | Multi_ux _ ->
       let selected, _ = Typeahead_controller.state controller in
       let to_string = Typeahead_controller.Private.to_string controller in
       (match selected with
        | [] ->
          {%html|
            <Skyline_text_v2.view ~color:%{`Secondary}>
              #{placeholder}
            </>
          |}
        | [ item ] ->
          {%html|
            <Skyline_text_v2.view ~color:%{`Default}>
              #{to_string item}
            </>
          |}
        | _ :: _ :: _ ->
          let count = List.length selected in
          let tooltip_text = List.map selected ~f:to_string |> String.concat ~sep:", " in
          {%html|
            <Skyline_text_v2.view ~color:%{`Default}>
              <span
                %{Skyline_tooltip_v2.text_attr tooltip_text}
                css="
                  text-decoration: underline dotted;
                  text-underline-offset: 2px;
                  cursor: default;
                  text-wrap: nowrap;
                "
              >
                #{[%string "%{count#Int} selected"]}
              </span>
            </>
          |})
     | Single_ux _ ->
       let selected, _ = Typeahead_controller.state controller in
       let to_string = Typeahead_controller.Private.to_string controller in
       (match selected with
        | None ->
          {%html|
            <Skyline_text_v2.view ~color:%{`Secondary}>
              #{placeholder}
            </>
          |}
        | Some item ->
          {%html|
            <Skyline_text_v2.view ~color:%{`Default}>
              #{to_string item}
            </>
          |})
     | Effect_only ->
       {%html|
        <Skyline_text_v2.view ~color:%{`Secondary}>
          #{placeholder}
        </>
       |})
;;

module Elements = struct
  let anchor ?test_selector ?(attrs = []) children =
    Skyline_field_v2.Content.make (fun ~size ~intent ~disabled ->
      let button_intent =
        match intent with
        | `Primary -> `Secondary
        | intent -> (intent :> Skyline_intent.t)
      in
      let size_adjustment =
        (* Adjust size to match [Select_input] *)
        match size with
        | `Xs | `Sm | `Md -> Attr.empty
        | `Lg -> Classes.py 1.5
      in
      let border_color =
        match button_intent with
        | `Primary -> Colors.Css_values.Border.primary
        | `Secondary -> Colors.Css_values.Border.default
        | `Danger -> Colors.Css_values.Border.danger
        | `Success -> Colors.Css_values.Border.success
        | `Warning -> Colors.Css_values.Border.warning
      in
      {%html|
        <Skyline_button_v2.view
          ~type_attr:%{Button}
          ~variant:%{Skyline_button_v2.Variant.Outlined}
          ~disabled
          ~intent:%{button_intent}
          ~size
          ~on_click:%{Effect.Ignore}
          %{Select_input.Private.anchor_style ~border_color}
          %{size_adjustment}
          %{Test_selector.attr_of_opt test_selector}
          *{attrs}
        >
          <div
            *{Classes.[ w_full; flex; items_center; justify_between; gap 1. ]}
            css="text-wrap: nowrap"
          >
            *{children}
            <Skyline_button_v2.Icon.view ~icon:%{Lucide.chevron_down} />
          </div>
        </>
      |})
  ;;
end

let search_input_wrapper_style ~size =
  let padding = Typeahead_suggestions.popover_padding_for_size size in
  [%css {|padding: #{padding#Css_gen.Length};|}]
;;

(** The select-style popover contents: a search input above the suggestions list. This is
    a pure view function; the controller only supplies state and behavior (input state,
    keyboard navigation, selection effects). *)
let popover_contents ?render_popover_contents ?render_suggestion ~size controller =
  {%html|
    <Typeahead_suggestions.listbox_container>
      <div %{search_input_wrapper_style ~size}>
        <Skyline_field_v2.view ~size ~intent:%{`Primary}>
          <Skyline_text_input_v2.content
            autofocus=%{true}
            %{Typeahead_controller.Private.for_select_search_input controller}
            css="min-width: 14ch"
            ~placeholder:%{"Search..."}
            ~state:%{Typeahead_controller.Private.combobox_input_state controller}
          />
        </>
      </div>
      <Typeahead_suggestions.suggestions_list
        ~controller
        ?render_popover_contents
        ?render_suggestion
        ~size
      />
    </>
  |}
;;

let attr ?(popover_size = `Sm) ?render_popover_contents ?render_suggestion controller =
  Typeahead_controller.Private.for_select_anchor
    controller
    ~contents:
      (popover_contents
         ?render_popover_contents
         ?render_suggestion
         ~size:popover_size
         controller)
;;

let content
  (type a selection)
  ?test_selector
  ?(attrs = [])
  ?popover_size
  ?render_popover_contents
  ?render_selection
  ?render_suggestion
  ~placeholder
  ~(controller : (a, selection) Typeahead_controller.t)
  ()
  =
  let attr = attr ?popover_size ?render_popover_contents ?render_suggestion controller in
  {%html|
    <Elements.anchor ?test_selector *{attrs} %{attr}>
      %{render_button_content ~render_selection ~placeholder ~controller}
    </>
  |}
;;

module For_docs = struct
  let ml_filepath = [%here].pos_fname
end
