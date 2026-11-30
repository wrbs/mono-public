open! Core
open Bonsai_web

module Selection_mode : sig
  (** Controls how the controller tracks selection and what payload is delivered to
      [on_select]. *)
  type ('a, 'selection, 'on_select_payload) t =
    | Single_ux :
        { comparator :
            (module Comparator.S with type t = 'a and type comparator_witness = 'cmp)
        }
        -> ('a, 'a option, 'a option) t
    (** Standard behavior. The controller stores the selected item as an ['a option],
        shows that selection in the input, and [on_select] receives the selected item as
        an ['a option]. *)
    | Effect_only : ('a, unit, 'a) t
    (** Stateless "search and act" behavior. The controller does not retain a selected
        item, resets the input after each selection, and [on_select] receives the selected
        item directly as an ['a]. *)
    | Multi_ux :
        { comparator :
            (module Comparator.S with type t = 'a and type comparator_witness = 'cmp)
        ; clear_input_after_selection : bool
        }
        -> ('a, 'a list, 'a list) t
    (** Multi-select behavior. The controller stores a list of selected items and toggles
        items on each selection (adding if absent, removing if already selected). The
        popover stays open after each selection so the user can continue picking.
        [clear_input_after_selection] controls whether each pick clears the search input.
        [on_select] receives the full list after each toggle. *)

  type ('a, 'selection) packed = T : ('a, 'selection, _) t -> ('a, 'selection) packed

  (** Convenience constructor for [Single_ux]. *)
  val single_ux
    :  (module Comparator.S with type t = 'a and type comparator_witness = 'cmp)
    -> ('a, 'a option, 'a option) t

  (** Convenience constructor for [Multi_ux]. [clear_input_after_selection] defaults to
      [true]. *)
  val multi_ux
    :  ?clear_input_after_selection:bool
    -> (module Comparator.S with type t = 'a and type comparator_witness = 'cmp)
    -> ('a, 'a list, 'a list) t
end

(** Stateful controller for typeahead inputs. Owns query state, open/close state, the
    popover, the focusable list, and filtering. Created via [component], consumed by
    [Skyline.Typeahead.Combobox_input.content] and
    [Skyline.Typeahead.Select_input.content]. *)
type ('a, 'selection) t

module Highlighted_splits = Highlighted_splits

(** Creates a typeahead controller.

    - [~selection_mode] - controls how selections are tracked. [Single_ux] saves the
      selected item and updates the input text. [Effect_only] does not save any selection
      and resets the input after each selection. Use [Effect_only] when the selection is
      immediately handled in an effect (e.g. by updating some external state) and the
      component should reset after each selection.
    - [?on_select] - effect run whenever the user selects an item. The payload depends on
      the selection mode; see [Selection_mode] for more information.
    - [?state] - a [(selected, set_selected)] pair. Use this if you need a controlled
      selection state, e.g. if the selection must live outside the component.
    - [?open_state] - a [(is_open, set_is_open)] pair for the popover open/closed state.
      Same controlled/uncontrolled semantics as [?state].
    - [~to_string] - converts items to the text shown in the input after selection and
      when arrowing through suggestions. Also used for the default suggestion rendering.
    - [~data] - source of suggestions, either local or RPC-backed *)
val component
  :  selection_mode:('a, 'selection, 'on_select_payload) Selection_mode.t
  -> ?state:'selection Bonsai.t * ('selection -> unit Effect.t) Bonsai.t
  -> ?open_state:bool Bonsai.t * (bool -> unit Effect.t) Bonsai.t
  -> ?on_select:('on_select_payload -> unit Effect.t) Bonsai.t
  -> to_string:('a -> string)
  -> data:'a Typeahead_data_source.t
  -> Bonsai.graph @ local
  -> ('a, 'selection) t Bonsai.t

(** The current selection and its setter.

    The setter is a pure state update: it does not close the popover or fire [on_select].
    Use this setter for programmatic state writes (e.g. a "clear all" or "set preset"
    button). *)
val state : ('a, 'selection) t -> 'selection * ('selection -> unit Effect.t)

(** Set the input text and search query, and open the popover, as if the user typed the
    query. Does not change the selection or fire [on_select]. *)
val set_query_and_open : (_, _) t -> string -> unit Effect.t

(** Move focus to the next suggestion, matching the combobox input's ArrowDown behavior.
    When focus moves, the combobox input text is updated to display the focused
    suggestion. *)
val focus_next_suggestion : (_, _) t -> unit Effect.t

(** Move focus to the previous suggestion, matching the combobox input's ArrowUp behavior.
    When focus moves, the combobox input text is updated to display the focused
    suggestion. *)
val focus_prev_suggestion : (_, _) t -> unit Effect.t

(** Library-private APIs consumed by [Typeahead_combobox_input], [Typeahead_select_input],
    and [Typeahead_suggestions]. Please don't use these APIs. *)
module Private : sig
  (** The [to_string] function passed to [component]. Useful for rendering selected items
      in view components. *)
  val to_string : ('a, _) t -> 'a -> string

  (** Select an item ([Some]) or clear the selection ([None]). Updates the selection
      state, fires [on_select], resets the query appropriately for the selection mode, and
      closes the popover as part of the selection effect, unless the selection mode keeps
      it open for further picks ([Multi_ux]). *)
  val select_item : ('a, _) t -> 'a option -> unit Effect.t

  (** Remove a single item from a [Multi_ux] selection. Only available for [Multi_ux]
      controllers (enforced by the ['a list] constraint). *)
  val deselect_item : ('a, 'a list) t -> 'a -> unit Effect.t

  (** The selection mode for the controller. *)
  val selection_mode : ('a, 'selection) t -> ('a, 'selection) Selection_mode.packed

  (** The current (filtered) suggestions, in display order. *)
  val suggestions : ('a, _) t -> 'a list

  (** The roving-tabindex state for the suggestion rows. Gives view code
      [Bonsai_web_focusable_list.container_attr] for the rows' container and [focusable]
      for the active row. *)
  val focusable_list : (_, _) t -> int Bonsai_web_focusable_list.t

  (** Per-row attrs for the suggestion at [index]: roving tabindex/click-to-focus from the
      focusable list, plus the data attrs the controller's scroll-into-view effect uses to
      find the focused row. *)
  val suggestion_item_attr : (_, _) t -> index:int -> Vdom.Attr.t

  (** Splits a string into highlighted/unhighlighted segments based on the current search
      query. The search query remains stable while arrow-key navigation previews
      suggestions in the text input. View code should use this when rendering suggestions
      so that search matches are highlighted. *)
  val highlight : (_, _) t -> string -> Highlighted_splits.t

  (** For combobox-style anchors where the text input is the anchor. Includes anchor-aware
      autoclose (clicking the anchor does not close the popover). [contents] is the
      popover contents, rendered at view time. *)
  val for_combobox_anchor : (_, _) t -> contents:Vdom.Node.t -> Vdom.Attr.t

  (** The query state pair [(value, set_value)] for the typeahead's text input: the
      combobox-style anchor input ([~state] on [Skyline_text_input_v2.Composite.input]) or
      the search input inside a select-style popover. Setting the value also opens the
      popover. *)
  val combobox_input_state : (_, _) t -> string * (string -> unit Effect.t)

  (** Interaction attrs for combobox-style inputs. Handles keyboard navigation (arrow
      keys, Enter, Escape) and blur-to-close-and-reset. Attach this to the text input
      element inside the anchor (e.g. via [~attrs] on
      [Skyline_text_input_v2.Composite.input]). Does not include value binding or
      on_input; those are provided by {!combobox_input_state}.

      [~on_backspace_when_empty] is the effect to fire when the user presses Backspace
      with an empty input. Callers that want the default "remove the rightmost chip"
      behavior should pass [deselect_last]. Backspace while the input has text always
      falls through to normal text editing.

      [?on_arrow_left_at_start] fires when the user presses ArrowLeft with the cursor at
      the beginning of the text input. It is intended for callers that want to move focus
      into a preceding element (e.g. the rightmost selection chip) when the user tries to
      "walk off the left edge" of the input.

      [?tab_selects_current_item] (default [false]) makes Tab (without Shift) commit the
      currently focused suggestion, like Enter, and close the popover. The Tab keypress is
      swallowed so the commit is visible before focus moves; when there is nothing to
      commit (popover closed or no suggestions), Tab falls through to normal focus
      navigation. *)
  val for_combobox_input
    :  on_backspace_when_empty:unit Effect.t
    -> ?on_arrow_left_at_start:unit Effect.t
    -> ?tab_selects_current_item:bool
    -> (_, _) t
    -> Vdom.Attr.t

  (** Imperatively focus the combobox text input. The focus hook is included in
      [for_combobox_input]. *)
  val focus_combobox_input : (_, _) t -> unit Effect.t

  (** For select-style anchors where a button is the anchor. Includes click-to-open and
      click-outside autoclose behavior. [contents] is the popover contents, rendered at
      view time; [Typeahead_select_input] renders the default contents (a search input
      above the suggestions list). *)
  val for_select_anchor : (_, _) t -> contents:Vdom.Node.t -> Vdom.Attr.t

  (** Keyboard navigation for the search input inside a select-style popover: arrow keys
      move suggestion focus and preview the focused suggestion in the input, Enter selects
      the focused suggestion, and Escape closes the popover. The input's value binding is
      provided by {!combobox_input_state}. *)
  val for_select_search_input : (_, _) t -> Vdom.Attr.t

  (** The Bonsai path id for the controller's state. Useful for scoping DOM queries (e.g.
      via data attributes) to a specific controller instance. *)
  val path_id : (_, _) t -> string

  (** Removes the most recent item from the selection. For [Single_ux] this clears the
      selection; for [Multi_ux] it drops the rightmost chip; for [Effect_only] it is
      [Effect.Ignore]. This is the typical value to pass as [~on_backspace_when_empty]. *)
  val deselect_last : (_, _) t -> unit Effect.t
end

module For_testing : sig
  (** The current query string shown in the text input. *)
  val query : (_, _) t -> string

  (** Imperatively open the popover. *)
  val open_ : (_, _) t -> unit Effect.t
end

module For_docs : sig
  val ml_filepath : string
end
