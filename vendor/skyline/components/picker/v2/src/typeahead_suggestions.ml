open! Core
open! Private_skyline_prelude
module Focusable_list = Bonsai_web_focusable_list

let popover_padding_for_size = function
  | `Xs -> `Px 1
  | `Sm -> `Px 2
  | `Md | `Lg -> `Px 4
;;

let suggestion_list_style ~size =
  let padding = popover_padding_for_size size in
  [%css
    {|
      display: flex;
      flex-direction: column;
      flex: 1 1 auto;
      min-height: 0;
      overflow-y: auto;
      padding: #{padding#Css_gen.Length};
    |}]
;;

module Selection_checkbox = struct
  let checkbox_size_for_suggestion_size = function
    | `Xs -> `Xs
    | `Sm -> `Sm
    | `Md | `Lg ->
      (* We map [`Md] to [`Lg] just because we think the Lg checkbox looks a bit better
         next to the Md text that [Private_skyline_listbox.Item] uses internally. *)
      `Lg
  ;;

  (** An inert checkbox. Not clickable or interactable at all. *)
  let view ~suggestion_size ~checked () =
    let size = checkbox_size_for_suggestion_size suggestion_size in
    let state = checked, fun (_ : bool) -> Effect.Ignore in
    {%html|
      <Skyline_field_v2.view ~size ~intent:%{`Primary} css="pointer-events: none">
        <Skyline_checkbox_input_v2.content ~state css="line-height: 1em" />
      </>
    |}
  ;;
end

let is_multi_selected
  (type a selection)
  (controller : (a, selection) Typeahead_controller.t)
  : (a -> bool) option
  =
  match Typeahead_controller.Private.selection_mode controller with
  | T (Single_ux _) | T Effect_only -> None
  | T (Multi_ux { comparator = comparator_m; _ }) ->
    let module C = (val comparator_m) in
    let compare a b = Base.Comparator.compare C.comparator a b in
    let selected, (_ : a list -> unit Effect.t) = Typeahead_controller.state controller in
    Some (fun item -> List.exists selected ~f:(fun x -> compare x item = 0))
;;

let suggestions_list
  ~controller
  ?(render_popover_contents = Fn.id)
  ?render_suggestion
  ~size
  ()
  =
  let on_select_item item =
    Typeahead_controller.Private.select_item controller (Some item)
  in
  let suggestions = Typeahead_controller.Private.suggestions controller in
  let render_suggestion =
    let render =
      match render_suggestion with
      | Some render -> render
      | None ->
        let to_string = Typeahead_controller.Private.to_string controller in
        fun item ~highlight -> highlight (to_string item) |> Highlighted_splits.view
    in
    let highlight = Typeahead_controller.Private.highlight controller in
    fun item -> render item ~highlight
  in
  let suggestions_list =
    if List.is_empty suggestions
    then Node.none
    else (
      let focusable_list = Typeahead_controller.Private.focusable_list controller in
      let is_multi_selected = is_multi_selected controller in
      let focusable = Focusable_list.focusable focusable_list in
      let on_mousedown (evt : Js_of_ocaml.Dom_html.mouseEvent Js_of_ocaml.Js.t) =
        (* Keep focus on the active search input when clicking a suggestion or using the
           scrollbar. *)
        evt##preventDefault;
        Effect.Ignore
      in
      let items =
        List.mapi suggestions ~f:(fun index item ->
          let is_active =
            match focusable with
            | Some id -> id = index
            | None -> false
          in
          let on_click _ = on_select_item item in
          let content =
            match is_multi_selected with
            | None -> render_suggestion item
            | Some is_multi_selected ->
              {%html|
                <div
                  css="
                    display: flex;
                    align-items: center;
                    gap: 8px;
                  "
                >
                  <Selection_checkbox.view
                    ~checked:%{is_multi_selected item}
                    ~suggestion_size:%{size}
                  />
                  %{render_suggestion item}
                </div>
              |}
          in
          {%html|
            <Private_skyline_listbox.Item.view
              ~size
              ~is_active
              ~is_disabled:%{false}
              *{[ Typeahead_controller.Private.suggestion_item_attr controller ~index
                ; Attr.on_click_js_of_ocaml on_click
                ]}
            >
              %{content}
            </>
          |})
      in
      {%html|
        <div
          %{Focusable_list.container_attr focusable_list}
          %{suggestion_list_style ~size}
          %{Attr.on_mousedown_js_of_ocaml on_mousedown}
        >
          *{items}
        </div>
      |})
  in
  render_popover_contents suggestions_list
;;

let listbox_container_style =
  {%css|
    display: flex;
    flex-direction: column;
    overflow: hidden;
  |}
;;

let listbox_container children =
  {%html|
    <Private_skyline_listbox.Container.view %{listbox_container_style}>
      *{children}
    </>
  |}
;;
