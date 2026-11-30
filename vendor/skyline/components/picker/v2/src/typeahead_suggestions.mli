(** Pure view helpers shared by [Typeahead_combobox_input] and [Typeahead_select_input]
    for rendering typeahead popover contents. Everything here is plain view code built on
    [Typeahead_controller]'s state and behavior accessors; no [graph] is involved. *)

open! Core
open! Private_skyline_prelude

(** The suggestions list: focusable listbox rows (with inert checkboxes in multi-select
    mode), wrapped by [render_popover_contents]. Renders as [Vdom.Node.none] (still
    wrapped) when there are no suggestions.

    Clicking a row selects it via [Typeahead_controller.Private.select_item], which also
    closes the popover (unless the selection mode keeps it open).

    - [?render_popover_contents] wraps the suggestions list. When omitted, the suggestions
      list is rendered directly.
    - [?render_suggestion] renders one suggestion row. When omitted, suggestions render as
      the controller's [to_string] with query-match highlighting.
    - [size] sizes the rows; it should match the popover's other chrome. *)
val suggestions_list
  :  controller:('a, _) Typeahead_controller.t
  -> ?render_popover_contents:(Vdom.Node.t -> Vdom.Node.t)
  -> ?render_suggestion:('a -> highlight:(string -> Highlighted_splits.t) -> Vdom.Node.t)
  -> size:Skyline_size.t
  -> unit
  -> Vdom.Node.t

(** The listbox container that typeahead popover contents sit in. Establishes listbox
    semantics for the suggestion rows. *)
val listbox_container : Vdom.Node.t list -> Vdom.Node.t

(** The interior padding used within typeahead popovers *)
val popover_padding_for_size : Skyline_size.t -> Css_gen.Length.t
