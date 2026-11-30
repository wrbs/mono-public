open! Core
open! Private_skyline_prelude
module Segmented_input = Private_skyline_segmented_input

let zero_pad ~width value =
  let pad_len = max 0 (width - String.length value) in
  String.make pad_len '0' ^ value
;;

let validate_numeric_range ~max value =
  match Int.of_string_opt value with
  | None -> value, Some (Error.of_string "not a number")
  | Some n when n >= 0 && n <= max -> value, None
  | Some n -> value, Some (Error.create_s [%message "out of range" (n : int) (max : int)])
;;

module Precision = Segmented_input.Fractional_second_precision

let fraction_string precision parts =
  zero_pad
    ~width:(Precision.digits precision)
    (Int.to_string (Precision.of_parts precision parts))
;;

let hh_config : Segmented_input.Segment_spinbutton.Config.t =
  Segmented_input.Segment_spinbutton.Config.make_numeric
    ~placeholder:"HH"
    ~aria_label:"hours"
    ~min:0
    ~max:23
    ~step:6
    ()
;;

let mm_config : Segmented_input.Segment_spinbutton.Config.t =
  Segmented_input.Segment_spinbutton.Config.make_numeric
    ~placeholder:"MM"
    ~aria_label:"minutes"
    ~min:0
    ~max:59
    ~step:15
    ()
;;

let ss_config : Segmented_input.Segment_spinbutton.Config.t =
  Segmented_input.Segment_spinbutton.Config.make_numeric
    ~placeholder:"SS"
    ~aria_label:"seconds"
    ~min:0
    ~max:59
    ~step:15
    ()
;;

let frac_config precision : Segmented_input.Segment_spinbutton.Config.t =
  Segmented_input.Segment_spinbutton.Config.make_numeric
    ~placeholder:(Precision.placeholder precision)
    ~aria_label:(Precision.aria_label precision)
    ~min:0
    ~max:(Precision.max_value precision)
    ~step:(Precision.step precision)
    ()
;;

type hh_mm =
  hh:Segmented_input.Segment_spinbutton.t * mm:Segmented_input.Segment_spinbutton.t

type hh_mm_ss =
  hh:Segmented_input.Segment_spinbutton.t
  * mm:Segmented_input.Segment_spinbutton.t
  * ss:Segmented_input.Segment_spinbutton.t

type hh_mm_ss_frac =
  hh:Segmented_input.Segment_spinbutton.t
  * mm:Segmented_input.Segment_spinbutton.t
  * ss:Segmented_input.Segment_spinbutton.t
  * frac:Segmented_input.Segment_spinbutton.t

module Format = struct
  type _ gadt =
    | HH_MM : hh_mm gadt
    | HH_MM_SS : hh_mm_ss gadt
    | HH_MM_SS_ms : hh_mm_ss_frac gadt
    | HH_MM_SS_us : hh_mm_ss_frac gadt
    | HH_MM_SS_ns : hh_mm_ss_frac gadt

  type packed = T : _ gadt -> packed

  type t =
    | HH_MM
    | HH_MM_SS
    | HH_MM_SS_ms
    | HH_MM_SS_us
    | HH_MM_SS_ns
  [@@deriving sexp_of, equal]

  let to_packed = function
    | HH_MM -> T HH_MM
    | HH_MM_SS -> T HH_MM_SS
    | HH_MM_SS_ms -> T HH_MM_SS_ms
    | HH_MM_SS_us -> T HH_MM_SS_us
    | HH_MM_SS_ns -> T HH_MM_SS_ns
  ;;

  let of_gadt (type s) (gadt : s gadt) : t =
    match gadt with
    | HH_MM -> HH_MM
    | HH_MM_SS -> HH_MM_SS
    | HH_MM_SS_ms -> HH_MM_SS_ms
    | HH_MM_SS_us -> HH_MM_SS_us
    | HH_MM_SS_ns -> HH_MM_SS_ns
  ;;
end

module Style = struct
  let container ~disabled ~size ~intent =
    let container_base =
      {%css|
        box-sizing: border-box;
        display: inline-flex;
        align-items: center;
        width: 100%;
        border-width: 1px;
        border-style: solid;
        background-color: %{Skyline_tokens_v2.Colors.Css_values.Background.input};
        color: %{Skyline_tokens_v2.Colors.Css_values.Text.default};
        cursor: text;
        font-family: #{Skyline_tokens_v2.Font.Family.monospace#Skyline_tokens_v2.Font.Family};
      |}
    in
    let container_size size =
      (* Set the size via min-height to dodge border issues like [Skyline_button_v2]. *)
      (* NOTE: The container is responsible for vertically centering contents. *)
      Attr.many
        (match size with
         | `Xs -> Classes.[ min_h 4.5; px 0.5; rounded_xs; text_xs ]
         | `Sm -> Classes.[ min_h 6.; px 1.; rounded_xs; text_sm ]
         | `Md -> Classes.[ min_h 7.; px 2.; rounded_sm; text_sm ]
         | `Lg -> Classes.[ min_h 8.; px 2.; rounded_md; text_sm ])
    in
    let focus_color (intent : Skyline_field_v2.Intent.t) =
      let border, shadow =
        match intent with
        | `Primary -> Colors.Css_values.Border.primary, Colors.Css_values.Shadow.primary
        | `Danger -> Colors.Css_values.Border.danger, Colors.Css_values.Shadow.danger
        | `Success -> Colors.Css_values.Border.success, Colors.Css_values.Shadow.success
        | `Warning -> Colors.Css_values.Border.warning, Colors.Css_values.Shadow.warning
      in
      {%css|
        &:focus-within,
        &.for-testing--force-focus-visible {
          @media not (prefers-reduced-motion: reduce) {
            transition: box-shadow 150ms ease-in-out;
          }
          border-color: %{border};
          box-shadow: 0 0 0 3px %{shadow};
        }
      |}
    in
    let container_colors ~disabled (intent : Skyline_field_v2.Intent.t) =
      if disabled
      then
        {%css|
          background-color: %{Colors.Css_values.Background.input_disabled};
          color: %{Colors.Css_values.Text.disabled};
          border-color: %{Colors.Css_values.Border.default};
        |}
      else (
        match intent with
        | `Primary -> Classes.border_default
        | `Danger -> Classes.border_danger
        | `Success -> Classes.border_success
        | `Warning -> Classes.border_warning)
    in
    Attr.many
      [ container_base
      ; container_colors ~disabled intent
      ; (if disabled then Attr.empty else focus_color intent)
      ; container_size size
      ]
  ;;

  let part ~disabled ~is_valid ~is_placeholder size intent =
    let part_base =
      {%css|
        display: inline-block;
        outline: none;
        font-family: inherit;
        color: inherit;
        width: fit-content;
      |}
    in
    let part_color (intent : Skyline_field_v2.Intent.t) =
      let background, text, hover_background =
        match intent with
        | `Primary ->
          ( Colors.Css_values.Background.primary
          , Colors.Css_values.Text.on_filled_primary
          , Colors.Css_values.Background.primary_ghost_hover )
        | `Danger ->
          ( Colors.Css_values.Background.danger
          , Colors.Css_values.Text.on_filled_danger
          , Colors.Css_values.Background.danger_ghost_hover )
        | `Success ->
          ( Colors.Css_values.Background.success
          , Colors.Css_values.Text.on_filled_success
          , Colors.Css_values.Background.success_ghost_hover )
        | `Warning ->
          ( Colors.Css_values.Background.warning
          , Colors.Css_values.Text.on_filled_warning
          , Colors.Css_values.Background.warning_ghost_hover )
      in
      {%css|
        &:hover,
        &.for-testing--force-hover {
          background-color: %{hover_background};
        }
        &:focus {
          background-color: %{background};
          color: %{text};
        }
      |}
    in
    let part_size size =
      Attr.many
        (match size with
         | `Xs -> Classes.[ px 0.5; rounded_xs ]
         | `Sm -> Classes.[ px 0.5; rounded_xs ]
         | `Md -> Classes.[ px 0.5; rounded_xs ]
         | `Lg -> Classes.[ px 0.5; rounded_sm ])
    in
    let part_invalid = {%css|color: %{Colors.Css_values.Text.danger};|} in
    let part_placeholder = {%css|color: %{Colors.Css_values.Text.input_placeholder};|} in
    Attr.many
      [ part_base
      ; part_size size
      ; (if disabled then Attr.empty else part_color intent)
      ; (if is_valid then Attr.empty else part_invalid)
      ; (if is_placeholder && not disabled then part_placeholder else Attr.empty)
      ]
  ;;

  let clock_icon ~disabled ~size ~intent =
    let clock_icon_base =
      Attr.many
        [ {%css|
            color: %{Colors.Css_values.Text.secondary};
            display: inline-flex;
            align-self: center;
            cursor: pointer;
            margin-left: auto;
            &:focus-visible,
            &.for-testing--force-focus-visible {
              outline-style: solid;
              outline-width: 2px;
              outline-offset: -2px;
            }
          |}
        ]
    in
    let clock_icon_colors (intent : Skyline_field_v2.Intent.t) =
      Attr.many
        (match intent with
         | `Primary -> Classes.[ bg_primary_ghost_hover; outline_primary_focus_visible ]
         | `Danger -> Classes.[ bg_danger_ghost_hover; outline_danger_focus_visible ]
         | `Success -> Classes.[ bg_success_ghost_hover; outline_success_focus_visible ]
         | `Warning -> Classes.[ bg_warning_ghost_hover; outline_warning_focus_visible ])
    in
    let clock_icon_size size =
      Attr.many
        (match size with
         | `Xs -> Classes.[ p 0.5; rounded_xs ]
         | `Sm -> Classes.[ p 0.75; rounded_xs ]
         | `Md -> Classes.[ p 0.75; rounded_xs ]
         | `Lg -> Classes.[ p 0.75; rounded_sm ])
    in
    Attr.many
      [ clock_icon_base
      ; (if disabled then Attr.empty else clock_icon_colors intent)
      ; clock_icon_size size
      ; (if disabled then {%css|cursor: default;|} else Attr.empty)
      ]
  ;;
end

let set_spinbutton (sb : Segmented_input.Segment_spinbutton.t) v =
  sb.apply_action (Segmented_input.Segment_state.Action.Set_value (fun _ -> v))
;;

let time_to_string ~format time =
  let { Time_ns.Span.Parts.hr; min; _ } = Time_ns.Ofday.to_parts time in
  let hh_mm =
    [%string
      "%{zero_pad ~width:2 (Int.to_string hr)}:%{zero_pad ~width:2 (Int.to_string min)}"]
  in
  match (format : Format.t) with
  | HH_MM -> hh_mm
  | HH_MM_SS -> Time_ns.Ofday.to_sec_string time
  | HH_MM_SS_ms -> Time_ns.Ofday.to_millisecond_string time
  | HH_MM_SS_us -> Time_ns.Ofday.to_microsecond_string time
  | HH_MM_SS_ns -> Time_ns.Ofday.to_nanosecond_string time
;;

let copy ~format ~set_clipboard_value ~prevent_default value =
  let is_selection_empty =
    (let open Js_of_ocaml in
     let%bind.Option window = Browser_expert.Global.window () in
     let%map.Option selection = window##.document##getSelection |> Js.Opt.to_option in
     selection##.isCollapsed |> Js.to_bool)
    |> Option.value ~default:false
  in
  match is_selection_empty, value with
  | true, Some v ->
    set_clipboard_value (time_to_string ~format v);
    prevent_default ();
    true
  | false, _ | _, None ->
    (* If the user has directly selected some text, or if the time input is
       invalid/incomplete, fall back to the native browser copy behavior. *)
    false
;;

let cut ~disabled ~format ~set_clipboard_value ~prevent_default value =
  if disabled
  then None
  else (
    match copy ~format ~set_clipboard_value ~prevent_default value with
    | true -> Some None
    | false -> None)
;;

let paste ~disabled ~clipboard_value ~prevent_default =
  if disabled
  then None
  else (
    match
      Option.try_with (fun () ->
        clipboard_value |> String.strip |> Time_ns.Ofday.of_string)
    with
    | Some v ->
      prevent_default ();
      Some (Some v)
    | None -> None)
;;

let open_native_picker ~id =
  Effect.of_thunk (fun () ->
    let open Js_of_ocaml in
    let element =
      let%bind.Option window = Browser_expert.Global.window () in
      let%bind.Option hidden_input =
        window##.document##getElementById ~elementId:(Js.string id) |> Js.Opt.to_option
      in
      Browser_expert.coerce ~to_:window##._HTMLInputElement_t hidden_input
    in
    Option.iter element ~f:(fun element -> element##showPicker))
;;

let const_ignore () = Vdom.Effect.Ignore

let view_with_error
  ?test_selector
  ?(attrs = [])
  ?(size = `Md)
  ?(intent = `Primary)
  ?(disabled = false)
  ~(format : Format.t)
  ~(hh : Segmented_input.Segment_spinbutton.t)
  ~(mm : Segmented_input.Segment_spinbutton.t)
  ~(ss : Segmented_input.Segment_spinbutton.t option)
  ~(frac : (Segmented_input.Segment_spinbutton.t * Precision.t) option)
  ~id
  ~(value : Time_ns.Ofday.t option)
  ()
  =
  let clock_icon =
    {%html|<Bonsai_web_icon.view ~size:%{`Em 1} ~icon:%{Lucide.clock} />|}
  in
  let part_style ~max (spinbutton : Segmented_input.Segment_spinbutton.t) =
    let is_valid =
      match spinbutton.state.value with
      | None -> true
      | Some v ->
        let (_ : string), error = validate_numeric_range ~max v in
        Option.is_none error
    in
    let is_placeholder = Option.is_none spinbutton.state.value in
    Style.part ~disabled ~is_valid ~is_placeholder size intent
  in
  let set_all_spinbuttons new_value =
    match new_value with
    | None ->
      let%bind.Effect (_ : string option) = set_spinbutton hh None in
      let%bind.Effect (_ : string option) = set_spinbutton mm None in
      let%bind.Effect (_ : string option) =
        match ss with
        | None -> Effect.return None
        | Some ss -> set_spinbutton ss None
      in
      let%bind.Effect (_ : string option) =
        match frac with
        | None -> Effect.return None
        | Some (frac, (_ : Precision.t)) -> set_spinbutton frac None
      in
      Effect.Ignore
    | Some time ->
      let parts = Time_ns.Ofday.to_parts time in
      let { Time_ns.Span.Parts.hr; min; sec; _ } = parts in
      let%bind.Effect (_ : string option) = set_spinbutton hh (Some (Int.to_string hr)) in
      let%bind.Effect (_ : string option) =
        set_spinbutton mm (Some (Int.to_string min))
      in
      let%bind.Effect (_ : string option) =
        match ss with
        | None -> Effect.return None
        | Some ss -> set_spinbutton ss (Some (Int.to_string sec))
      in
      let%bind.Effect (_ : string option) =
        match frac with
        | None -> Effect.return None
        | Some (frac, precision) ->
          set_spinbutton frac (Some (fraction_string precision parts))
      in
      Effect.Ignore
  in
  let hidden_input =
    match format with
    | HH_MM_SS_us | HH_MM_SS_ns ->
      (* We hide the hidden input for greater-than-millisecond precisions because
         current-generation browsers only support millisecond precision in the native
         picker, and supporting greater precision while the native <input> does not
         creates awkward interactions. *)
      None
    | HH_MM | HH_MM_SS | HH_MM_SS_ms ->
      let extra_attrs =
        [ {%css|
            visibility: hidden;
            padding: 0;
            margin: 0;
            border: none;
            height: 0;
            width: 0;
            user-select: none;
            /* High-DPI screenshot test fix: Reverting font metrics forces this hidden
            input to use system defaults. By default, <input> doesn't inherit these
            properties but some of our entrypoints override this behavior and then we get
            font metrics leaking into the shadow DOM. We disable that here.

            The problem is probably that because this input has zero width/height,
            inheriting font metrics causes Chrome to cache glyphs at compressed subpixel
            offsets, polluting the global cache and microscopically shifting the rendering
            of nearby visible text.

            There's no single cr-bug about this, but it appears the Chrome team just
            straight up disables subpixel hinting in their own integration tests:
            https://issues.chromium.org/issues/339041663#comment8
            Likely because subpixel rendering is so susceptible to cache pollution bugs
            like this.
            */
            font-family: revert;
            font-size: revert;
            line-height: revert;
          |}
        ; Attr.id id
        ; Attr.tabindex (-1)
        ; (* [step] is measured in seconds. Sub-millisecond formats intentionally omit the
             native picker because its value cannot represent their full precision. *)
          (match format with
           | Format.HH_MM -> Attr.empty
           | HH_MM_SS -> Attr.create "step" "1"
           | HH_MM_SS_ms -> Attr.create "step" "0.001"
           | HH_MM_SS_us | HH_MM_SS_ns -> Attr.empty)
        ]
      in
      let value_string = Option.value_map value ~default:"" ~f:(time_to_string ~format) in
      let on_input =
        Attr.on_input_js_of_ocaml (fun _event input_value ->
          let time =
            if String.is_empty input_value
            then None
            else Option.try_with (fun () -> Time_ns.Ofday.of_string input_value)
          in
          set_all_spinbuttons time)
      in
      Some
        {%html|
          <input
            type="time"
            *{extra_attrs}
            %{Attr.value value_string}
            %{on_input}
            ?{if disabled then Some Attr.disabled else None}
          />
        |}
  in
  let on_activate = open_native_picker ~id in
  let action_element, hidden_element =
    (* Browsers raise a [SecurityError] if [showPicker] is called from a cross-origin
       iframe (e.g. an app embedded in a VSCode webview), so we hide the picker button
       (and the hidden input backing it) there. Typing into the segments still works. *)
    match hidden_input with
    | Some hidden_input when not (Private_skyline_dom.Window.is_in_cross_origin_iframe ())
      ->
      ( Some
          (Segmented_input.Action_element.content
             ~on_activate
             ~attrs:[ Style.clock_icon ~disabled ~size ~intent ]
             [ clock_icon ])
      , Some (Segmented_input.Hidden_element.content [ hidden_input ]) )
    | Some (_ : Vdom.Node.t) | None -> None, None
  in
  let handle_copy (event : Js_of_ocaml.Dom_html.clipboardEvent Js_of_ocaml.Js.t) =
    Js_of_ocaml.Js.Opt.case event##.clipboardData const_ignore (fun clipboard_data ->
      let set_clipboard_value v =
        let open Js_of_ocaml in
        clipboard_data##setData (Js.string "text/plain") (Js.string v)
      in
      let prevent_default () = event##preventDefault in
      let (_ : bool) = copy ~format ~set_clipboard_value ~prevent_default value in
      Effect.Ignore)
  in
  let handle_cut (event : Js_of_ocaml.Dom_html.clipboardEvent Js_of_ocaml.Js.t) =
    Js_of_ocaml.Js.Opt.case event##.clipboardData const_ignore (fun clipboard_data ->
      let set_clipboard_value v =
        let open Js_of_ocaml in
        clipboard_data##setData (Js.string "text/plain") (Js.string v)
      in
      let prevent_default () = event##preventDefault in
      match cut ~disabled ~format ~set_clipboard_value ~prevent_default value with
      | Some o -> set_all_spinbuttons o
      | None -> Effect.Ignore)
  in
  let handle_paste (event : Js_of_ocaml.Dom_html.clipboardEvent Js_of_ocaml.Js.t) =
    Js_of_ocaml.Js.Opt.case event##.clipboardData const_ignore (fun clipboard_data ->
      let clipboard_value =
        let open Js_of_ocaml in
        clipboard_data##getData
          (* We use the more permissive ["text"] (rather than ["text/plain"]) in the read case *)
          (Js.string "text")
        |> Js.to_string
      in
      let prevent_default () = event##preventDefault in
      match paste ~disabled ~clipboard_value ~prevent_default with
      | Some o -> set_all_spinbuttons o
      | None -> Effect.Ignore)
  in
  let handle_keydown = Segmented_input.handle_select_all_keydown in
  let maybe_disabled_style =
    if disabled
    then
      {%css|
        cursor: auto;
        pointer-events: none;
      |}
    else Attr.empty
  in
  let is_segment_valid ~max (spinbutton : Segmented_input.Segment_spinbutton.t) =
    match spinbutton.state.value with
    | None -> true
    | Some v ->
      let (_ : string), error = validate_numeric_range ~max v in
      Option.is_none error
  in
  let on_click_prevent_default =
    Attr.on_click_js_of_ocaml (fun event ->
      event##preventDefault;
      Effect.Ignore)
  in
  let ss_segments =
    match ss with
    | None -> []
    | Some ss ->
      [ Segmented_input.Content.delimiter ~char:':' ()
      ; Segmented_input.Content.segment ~attrs:[ part_style ~max:59 ss ] ~segment:ss ()
      ]
  in
  let frac_segments =
    match frac with
    | None -> []
    | Some (frac, precision) ->
      let max = Precision.max_value precision in
      [ Segmented_input.Content.delimiter ~char:'.' ()
      ; Segmented_input.Content.segment ~attrs:[ part_style ~max frac ] ~segment:frac ()
      ]
  in
  let label_forwarding_target =
    (* Segments are [role="spinbutton"] <span>s, which native label forwarding ignores, so
       opt into [Skyline_field_v2]'s custom forwarding: clicking the field's label focuses
       this container, whose [on_focus] redirects to the first segment. *)
    if disabled
    then Attr.empty
    else Skyline_field_v2.Content.Expert.label_forwarding_target
  in
  let view =
    Segmented_input.view
      ?test_selector
      ~attrs:
        [ Classes.data_skyline_component "time-input"
        ; maybe_disabled_style
        ; label_forwarding_target
        ; Style.container ~disabled ~size ~intent
        ; Attr.many attrs
        ; on_click_prevent_default
        ; Attr.on_copy_js_of_ocaml handle_copy
        ; Attr.on_cut_js_of_ocaml handle_cut
        ; Attr.on_paste_js_of_ocaml handle_paste
        ; Attr.on_keydown_js_of_ocaml handle_keydown
        ]
      ~disabled
      ?action_element
      ?hidden_element
      ([ Segmented_input.Content.segment ~attrs:[ part_style ~max:23 hh ] ~segment:hh ()
       ; Segmented_input.Content.delimiter ~char:':' ()
       ; Segmented_input.Content.segment ~attrs:[ part_style ~max:59 mm ] ~segment:mm ()
       ]
       @ ss_segments
       @ frac_segments)
  in
  let error =
    let invalid_parts =
      List.filter_opt
        [ (if not (is_segment_valid ~max:23 hh) then Some "hours" else None)
        ; (if not (is_segment_valid ~max:59 mm) then Some "minutes" else None)
        ; (match ss with
           | Some ss when not (is_segment_valid ~max:59 ss) -> Some "seconds"
           | _ -> None)
        ; (match frac with
           | Some (frac, precision)
             when not (is_segment_valid ~max:(Precision.max_value precision) frac) ->
             Some (Precision.aria_label precision)
           | _ -> None)
        ]
    in
    match invalid_parts with
    | [] -> Ok ()
    | parts -> Or_error.error_s [%message "Invalid time" (parts : string list)]
  in
  view, error
;;

let create_frac_spinbuttons precision (local_ graph) : hh_mm_ss_frac Bonsai.t =
  let hh = Segmented_input.Segment_spinbutton.create hh_config graph in
  let mm = Segmented_input.Segment_spinbutton.create mm_config graph in
  let ss = Segmented_input.Segment_spinbutton.create ss_config graph in
  let frac = Segmented_input.Segment_spinbutton.create (frac_config precision) graph in
  let%arr hh and mm and ss and frac in
  ~hh, ~mm, ~ss, ~frac
;;

let create_spinbuttons (type s) (format : s Format.gadt) (local_ graph) : s Bonsai.t =
  match format with
  | HH_MM ->
    let hh = Segmented_input.Segment_spinbutton.create hh_config graph in
    let mm = Segmented_input.Segment_spinbutton.create mm_config graph in
    let%arr hh and mm in
    ~hh, ~mm
  | HH_MM_SS ->
    let hh = Segmented_input.Segment_spinbutton.create hh_config graph in
    let mm = Segmented_input.Segment_spinbutton.create mm_config graph in
    let ss = Segmented_input.Segment_spinbutton.create ss_config graph in
    let%arr hh and mm and ss in
    ~hh, ~mm, ~ss
  | HH_MM_SS_ms -> create_frac_spinbuttons Precision.Ms graph
  | HH_MM_SS_us -> create_frac_spinbuttons Precision.Us graph
  | HH_MM_SS_ns -> create_frac_spinbuttons Precision.Ns graph
;;

let parse_raw ?frac ~hh_raw ~mm_raw ~ss_raw () =
  let hh = zero_pad ~width:2 hh_raw in
  let mm = zero_pad ~width:2 mm_raw in
  let ss = zero_pad ~width:2 ss_raw in
  let frac_suffix =
    match frac with
    | None -> ""
    | Some frac -> [%string ".%{frac}"]
  in
  try Some (Time_ns.Ofday.of_string [%string "%{hh}:%{mm}:%{ss}%{frac_suffix}"]) with
  | _ -> None
;;

let parse_frac_time precision (spinbuttons : hh_mm_ss_frac) : Time_ns.Ofday.t option =
  let ~hh, ~mm, ~ss, ~frac = spinbuttons in
  match hh.state.value, mm.state.value, ss.state.value, frac.state.value with
  | Some hh_raw, Some mm_raw, Some ss_raw, Some frac_raw ->
    (* [Time_ns.Ofday.of_string] interprets the fraction as a decimal, so an out-of-range
       value like 1000 in a millisecond segment would otherwise silently parse as one
       second. Reject out-of-range fractions instead. *)
    let%bind.Option frac_value = Int.of_string_opt frac_raw in
    if frac_value < 0 || frac_value > Precision.max_value precision
    then None
    else (
      let frac =
        zero_pad ~width:(Precision.digits precision) (Int.to_string frac_value)
      in
      parse_raw ~frac ~hh_raw ~mm_raw ~ss_raw ())
  | _ -> None
;;

let parse_time (type s) (format : s Format.gadt) (spinbuttons : s)
  : Time_ns.Ofday.t option
  =
  match format with
  | HH_MM ->
    let ~hh, ~mm = spinbuttons in
    (match hh.state.value, mm.state.value with
     | Some hh_raw, Some mm_raw -> parse_raw ~hh_raw ~mm_raw ~ss_raw:"0" ()
     | _ -> None)
  | HH_MM_SS ->
    let ~hh, ~mm, ~ss = spinbuttons in
    (match hh.state.value, mm.state.value, ss.state.value with
     | Some hh_raw, Some mm_raw, Some ss_raw -> parse_raw ~hh_raw ~mm_raw ~ss_raw ()
     | _ -> None)
  | HH_MM_SS_ms -> parse_frac_time Precision.Ms spinbuttons
  | HH_MM_SS_us -> parse_frac_time Precision.Us spinbuttons
  | HH_MM_SS_ns -> parse_frac_time Precision.Ns spinbuttons
;;

let unparse_frac_time
  precision
  (spinbuttons : hh_mm_ss_frac)
  (value : Time_ns.Ofday.t option)
  : unit Effect.t
  =
  let ~hh, ~mm, ~ss, ~frac = spinbuttons in
  let set_all values =
    let hh_value, mm_value, ss_value, frac_value = values in
    let%bind.Effect (_ : string option) = set_spinbutton hh hh_value in
    let%bind.Effect (_ : string option) = set_spinbutton mm mm_value in
    let%bind.Effect (_ : string option) = set_spinbutton ss ss_value in
    let%bind.Effect (_ : string option) = set_spinbutton frac frac_value in
    Effect.Ignore
  in
  match value with
  | None -> set_all (None, None, None, None)
  | Some time ->
    let parts = Time_ns.Ofday.to_parts time in
    let { Time_ns.Span.Parts.hr; min; sec; _ } = parts in
    set_all
      ( Some (Int.to_string hr)
      , Some (Int.to_string min)
      , Some (Int.to_string sec)
      , Some (fraction_string precision parts) )
;;

let unparse_time
  (type s)
  (format : s Format.gadt)
  (spinbuttons : s)
  (value : Time_ns.Ofday.t option)
  : unit Effect.t
  =
  let set_hh_mm ~hh ~mm ~hr ~min =
    let%bind.Effect (_ : string option) = set_spinbutton hh (Some (Int.to_string hr)) in
    let%bind.Effect (_ : string option) = set_spinbutton mm (Some (Int.to_string min)) in
    Effect.Ignore
  in
  let clear_hh_mm ~hh ~mm =
    let%bind.Effect (_ : string option) = set_spinbutton hh None in
    let%bind.Effect (_ : string option) = set_spinbutton mm None in
    Effect.Ignore
  in
  match format with
  | HH_MM ->
    let ~hh, ~mm = spinbuttons in
    (match value with
     | None -> clear_hh_mm ~hh ~mm
     | Some time ->
       let { Time_ns.Span.Parts.hr; min; _ } = Time_ns.Ofday.to_parts time in
       set_hh_mm ~hh ~mm ~hr ~min)
  | HH_MM_SS ->
    let ~hh, ~mm, ~ss = spinbuttons in
    (match value with
     | None ->
       let%bind.Effect () = clear_hh_mm ~hh ~mm in
       let%bind.Effect (_ : string option) = set_spinbutton ss None in
       Effect.Ignore
     | Some time ->
       let { Time_ns.Span.Parts.hr; min; sec; _ } = Time_ns.Ofday.to_parts time in
       let%bind.Effect () = set_hh_mm ~hh ~mm ~hr ~min in
       let%bind.Effect (_ : string option) =
         set_spinbutton ss (Some (Int.to_string sec))
       in
       Effect.Ignore)
  | HH_MM_SS_ms -> unparse_frac_time Precision.Ms spinbuttons value
  | HH_MM_SS_us -> unparse_frac_time Precision.Us spinbuttons value
  | HH_MM_SS_ns -> unparse_frac_time Precision.Ns spinbuttons value
;;

let extract_hh_mm_ss_frac (type s) (format : s Format.gadt) (spinbuttons : s) =
  match format with
  | HH_MM ->
    let ~hh, ~mm = spinbuttons in
    hh, mm, None, None
  | HH_MM_SS ->
    let ~hh, ~mm, ~ss = spinbuttons in
    hh, mm, Some ss, None
  | HH_MM_SS_ms ->
    let ~hh, ~mm, ~ss, ~frac = spinbuttons in
    hh, mm, Some ss, Some (frac, Precision.Ms)
  | HH_MM_SS_us ->
    let ~hh, ~mm, ~ss, ~frac = spinbuttons in
    hh, mm, Some ss, Some (frac, Precision.Us)
  | HH_MM_SS_ns ->
    let ~hh, ~mm, ~ss, ~frac = spinbuttons in
    hh, mm, Some ss, Some (frac, Precision.Ns)
;;

module Controller = struct
  module State = struct
    type t = Time_ns.Ofday.t option
  end

  type t =
    | T :
        { format : 's Format.gadt
        ; segmented_state : ('s, Time_ns.Ofday.t) Segmented_input.State.t
        ; id : string
        }
        -> t

  let format (T { format; _ }) = Format.of_gadt format
  let value (T { segmented_state; _ }) = segmented_state.value

  let create_with_gadt (type s) (format : s Format.gadt) ?state (local_ graph)
    : t Bonsai.t
    =
    let spinbuttons = create_spinbuttons format graph in
    let id = Bonsai.path_id graph in
    let segmented_state =
      Segmented_input.State.create
        ~spinbuttons
        ~parse:(parse_time format)
        ~unparse:(unparse_time format)
        ~equal:[%equal: Time_ns.Ofday.t option]
        ?state
        graph
    in
    let%arr segmented_state and id in
    T { format; segmented_state; id }
  ;;

  let create ?(format = Format.HH_MM) ?state (local_ graph) =
    let (Format.T gadt) = Format.to_packed format in
    create_with_gadt gadt ?state graph
  ;;
end

let content ?test_selector ?attrs ~controller () =
  let (Controller.T { format; segmented_state; id }) = controller in
  let hh, mm, ss, frac = extract_hh_mm_ss_frac format segmented_state.spinbuttons in
  let value = segmented_state.value in
  Skyline_field_v2.Content.make' (fun ~size ~intent ~disabled ->
    view_with_error
      ?test_selector
      ?attrs
      ~size
      ~intent
      ~disabled
      ~format:(Format.of_gadt format)
      ~hh
      ~mm
      ~ss
      ~frac
      ~id
      ~value
      ())
;;

module For_docs = struct
  let ml_filepath = [%here].pos_fname
end

module For_testing = struct
  let copy = copy
  let cut = cut
  let paste = paste
end
