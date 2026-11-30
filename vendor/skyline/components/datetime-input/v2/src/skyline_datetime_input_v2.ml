open! Core
open! Private_skyline_prelude
module Segmented_input = Private_skyline_segmented_input

let zero_pad ~width value =
  let pad_len = max 0 (width - String.length value) in
  String.make pad_len '0' ^ value
;;

let validate_numeric_range ~min ~max value =
  match Int.of_string_opt value with
  | None -> value, Some (Error.of_string "not a number")
  | Some n when n >= min && n <= max -> value, None
  | Some n ->
    ( value
    , Some (Error.create_s [%message "out of range" (n : int) (min : int) (max : int)]) )
;;

module Precision = Segmented_input.Fractional_second_precision

module Format = struct
  type t =
    | HH_MM
    | HH_MM_SS
    | HH_MM_SS_ms
    | HH_MM_SS_us
    | HH_MM_SS_ns
  [@@deriving sexp_of, equal]

  let show_seconds = function
    | HH_MM -> false
    | HH_MM_SS | HH_MM_SS_ms | HH_MM_SS_us | HH_MM_SS_ns -> true
  ;;

  let precision = function
    | HH_MM | HH_MM_SS -> None
    | HH_MM_SS_ms -> Some Precision.Ms
    | HH_MM_SS_us -> Some Precision.Us
    | HH_MM_SS_ns -> Some Precision.Ns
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

  let delimiter ~disabled =
    if disabled
    then {%css|color: %{Colors.Css_values.Text.disabled};|}
    else {%css|color: %{Colors.Css_values.Text.secondary};|}
  ;;

  let date_time_delimiter_padding size =
    match size with
    | `Xs | `Sm -> {%css|padding: 0 1px;|}
    | `Md | `Lg -> {%css|padding: 0 2px;|}
  ;;

  let timezone_chip_text ~disabled =
    if disabled
    then {%css|color: %{Colors.Css_values.Text.disabled};|}
    else {%css|color: %{Colors.Css_values.Text.secondary};|}
  ;;

  let picker_icon ~disabled ~size ~intent =
    let picker_icon_base =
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
    let picker_icon_colors (intent : Skyline_field_v2.Intent.t) =
      Attr.many
        (match intent with
         | `Primary -> Classes.[ bg_primary_ghost_hover; outline_primary_focus_visible ]
         | `Danger -> Classes.[ bg_danger_ghost_hover; outline_danger_focus_visible ]
         | `Success -> Classes.[ bg_success_ghost_hover; outline_success_focus_visible ]
         | `Warning -> Classes.[ bg_warning_ghost_hover; outline_warning_focus_visible ])
    in
    let picker_icon_size size =
      Attr.many
        (match size with
         | `Xs -> Classes.[ p 0.5; rounded_xs ]
         | `Sm -> Classes.[ p 0.75; rounded_xs ]
         | `Md -> Classes.[ p 0.75; rounded_xs ]
         | `Lg -> Classes.[ p 0.75; rounded_sm ])
    in
    Attr.many
      [ picker_icon_base
      ; (if disabled then Attr.empty else picker_icon_colors intent)
      ; picker_icon_size size
      ; (if disabled then {%css|cursor: default;|} else Attr.empty)
      ]
  ;;
end

let set_spinbutton (sb : Segmented_input.Segment_spinbutton.t) v =
  sb.apply_action (Segmented_input.Segment_state.Action.Set_value (fun _ -> v))
;;

let yyyy_config ~today : Segmented_input.Segment_spinbutton.Config.t =
  Segmented_input.Segment_spinbutton.Config.make_numeric
    ~placeholder:"YYYY"
    ~aria_label:"year"
    ~min:1
    ~max:9999
    ~step:5
    ~default:(Date.year today)
    ()
;;

let mm_date_config : Segmented_input.Segment_spinbutton.Config.t =
  Segmented_input.Segment_spinbutton.Config.make_numeric
    ~placeholder:"MM"
    ~aria_label:"month"
    ~min:1
    ~max:12
    ~step:2
    ()
;;

let dd_config : Segmented_input.Segment_spinbutton.Config.t =
  Segmented_input.Segment_spinbutton.Config.make_numeric
    ~placeholder:"DD"
    ~aria_label:"day"
    ~min:1
    ~max:31
    ~step:7
    ()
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

let mm_time_config : Segmented_input.Segment_spinbutton.Config.t =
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

let fraction_config precision : Segmented_input.Segment_spinbutton.Config.t =
  Segmented_input.Segment_spinbutton.Config.make_numeric
    ~placeholder:(Precision.placeholder precision)
    ~aria_label:(Precision.aria_label precision)
    ~min:0
    ~max:(Precision.max_value precision)
    ~step:(Precision.step precision)
    ()
;;

type spinbuttons =
  { yyyy : Segmented_input.Segment_spinbutton.t
  ; month : Segmented_input.Segment_spinbutton.t
  ; day : Segmented_input.Segment_spinbutton.t
  ; hh : Segmented_input.Segment_spinbutton.t
  ; minute : Segmented_input.Segment_spinbutton.t
  ; second : Segmented_input.Segment_spinbutton.t option
  ; fraction : Segmented_input.Segment_spinbutton.t option
  }
[@@deriving sexp_of]

let create_spinbuttons ~format ~today (local_ graph) : spinbuttons Bonsai.t =
  let yyyy = Segmented_input.Segment_spinbutton.create (yyyy_config ~today) graph in
  let month = Segmented_input.Segment_spinbutton.create mm_date_config graph in
  let day = Segmented_input.Segment_spinbutton.create dd_config graph in
  let hh = Segmented_input.Segment_spinbutton.create hh_config graph in
  let minute = Segmented_input.Segment_spinbutton.create mm_time_config graph in
  let second =
    match format with
    | Format.HH_MM -> Bonsai.return None
    | HH_MM_SS | HH_MM_SS_ms | HH_MM_SS_us | HH_MM_SS_ns ->
      let%arr second = Segmented_input.Segment_spinbutton.create ss_config graph in
      Some second
  in
  let fraction =
    match Format.precision format with
    | None -> Bonsai.return None
    | Some precision ->
      let%arr fraction =
        Segmented_input.Segment_spinbutton.create (fraction_config precision) graph
      in
      Some fraction
  in
  let%arr yyyy and month and day and hh and minute and second and fraction in
  { yyyy; month; day; hh; minute; second; fraction }
;;

type local_datetime_parts =
  { year : int
  ; month : int
  ; day : int
  ; hour : int
  ; minute : int
  ; second : int
  ; fraction : string option
  }
[@@deriving sexp_of]

let parse_local_datetime_parts ~format (spinbuttons : spinbuttons) =
  let { yyyy; month; day; hh; minute; second; fraction } = spinbuttons in
  let parse_int (spinbutton : Segmented_input.Segment_spinbutton.t) =
    let%bind.Option raw_value = spinbutton.state.value in
    Int.of_string_opt raw_value
  in
  let%bind.Option year = parse_int yyyy
  and month = parse_int month
  and day = parse_int day
  and hour = parse_int hh
  and minute = parse_int minute in
  let%bind.Option second =
    if Format.show_seconds format
    then (
      let%bind.Option second in
      parse_int second)
    else Some 0
  in
  let%map.Option fraction =
    match Format.precision format with
    | None -> Some None
    | Some precision ->
      let%bind.Option fraction_value =
        let%bind.Option fraction in
        parse_int fraction
      in
      if fraction_value < 0 || fraction_value > Precision.max_value precision
      then None
      else
        Some
          (Some
             (zero_pad ~width:(Precision.digits precision) (Int.to_string fraction_value)))
  in
  { year; month; day; hour; minute; second; fraction }
;;

let date_of_parts ~year ~month ~day =
  Option.try_with (fun () -> Date.create_exn ~y:year ~m:(Month.of_int_exn month) ~d:day)
;;

let ofday_of_parts ?fraction ~hour ~minute ~second () =
  let base =
    [%string
      "%{zero_pad ~width:2 (Int.to_string hour)}:%{zero_pad ~width:2 (Int.to_string \
       minute)}:%{zero_pad ~width:2 (Int.to_string second)}"]
  in
  let ofday_string =
    match fraction with
    | None -> base
    | Some fraction -> [%string "%{base}.%{fraction}"]
  in
  Option.try_with (fun () -> Time_ns.Ofday.of_string ofday_string)
;;

let date_and_ofday_of_parts { year; month; day; hour; minute; second; fraction } =
  let%bind.Option date = date_of_parts ~year ~month ~day in
  let%map.Option ofday = ofday_of_parts ~hour ~minute ~second ?fraction () in
  date, ofday
;;

let time_ns_of_date_ofday ~zone ~prefer date ofday =
  match Time_ns.of_date_ofday_precise date ofday ~zone with
  | `Once t -> Some t
  | `Twice (earlier, later) ->
    Some
      (match prefer with
       | Timezone.Earlier_or_later.Earlier -> earlier
       | Later -> later)
  | `Never _ -> None
;;

let segment_int_or_default spinbutton ~min ~max ~default =
  match spinbutton.Segmented_input.Segment_spinbutton.state.value with
  | Some raw ->
    (match Int.of_string_opt raw with
     | Some value when value >= min && value <= max -> value
     | Some _ | None -> default)
  | None -> default
;;

let fallback_datetime_for_offset_suffix
  ~format
  ~zone
  ~prefer
  ~default_date
  (spinbuttons : spinbuttons)
  =
  let { yyyy; month; day; hh; minute; second; fraction } = spinbuttons in
  let date =
    let year = segment_int_or_default yyyy ~min:1 ~max:9999 ~default:0 in
    let month = segment_int_or_default month ~min:1 ~max:12 ~default:0 in
    let day = segment_int_or_default day ~min:1 ~max:31 ~default:0 in
    date_of_parts ~year ~month ~day |> Option.value ~default:default_date
  in
  let hour = segment_int_or_default hh ~min:0 ~max:23 ~default:0 in
  let minute = segment_int_or_default minute ~min:0 ~max:59 ~default:0 in
  let second =
    match second, Format.show_seconds format with
    | Some second, true -> segment_int_or_default second ~min:0 ~max:59 ~default:0
    | None, _ | Some _, false -> 0
  in
  let fraction =
    match Format.precision format, fraction with
    | None, _ -> None
    | Some precision, Some fraction ->
      Some
        (zero_pad
           ~width:(Precision.digits precision)
           (Int.to_string
              (segment_int_or_default
                 fraction
                 ~min:0
                 ~max:(Precision.max_value precision)
                 ~default:0)))
    | Some precision, None -> Some (String.make (Precision.digits precision) '0')
  in
  let%bind.Option ofday = ofday_of_parts ~hour ~minute ~second ?fraction () in
  match time_ns_of_date_ofday ~zone ~prefer date ofday with
  | Some value -> Some value
  | None ->
    (* The partially-entered wall time might be a DST gap. Fall back to midnight on the
       selected/default date so the noninteractive suffix keeps rendering while the input
       itself remains invalid. *)
    let%bind.Option ofday = ofday_of_parts ~hour:0 ~minute:0 ~second:0 () in
    time_ns_of_date_ofday ~zone ~prefer date ofday
;;

let parse_datetime ~format ~zone ~prefer spinbuttons : Time_ns.t option =
  let%bind.Option parts = parse_local_datetime_parts ~format spinbuttons in
  let%bind.Option date, ofday = date_and_ofday_of_parts parts in
  time_ns_of_date_ofday ~zone ~prefer date ofday
;;

let parse_datetime_preserving_matching_external_value
  ~format
  ~zone
  ~prefer
  ~external_value
  spinbuttons
  : Time_ns.t option
  =
  let%bind.Option parts = parse_local_datetime_parts ~format spinbuttons in
  let%bind.Option date, ofday = date_and_ofday_of_parts parts in
  match external_value with
  | Some external_value ->
    let external_date, external_ofday = Time_ns.to_date_ofday external_value ~zone in
    if Date.equal date external_date && Time_ns.Ofday.equal ofday external_ofday
    then Some external_value
    else time_ns_of_date_ofday ~zone ~prefer date ofday
  | None -> time_ns_of_date_ofday ~zone ~prefer date ofday
;;

let set_all_spinbuttons_from_parts (spinbuttons : spinbuttons) parts =
  let { yyyy; month; day; hh; minute; second; fraction } = spinbuttons in
  let set_spinbutton' spinbutton value =
    set_spinbutton spinbutton value |> Effect.ignore_m
  in
  let maybe_set_second value =
    match second with
    | None -> Effect.Ignore
    | Some second -> set_spinbutton' second value
  in
  let maybe_set_fraction value =
    match fraction with
    | None -> Effect.Ignore
    | Some fraction -> set_spinbutton' fraction value
  in
  match parts with
  | None ->
    Effect.Many
      [ set_spinbutton' yyyy None
      ; set_spinbutton' month None
      ; set_spinbutton' day None
      ; set_spinbutton' hh None
      ; set_spinbutton' minute None
      ; maybe_set_second None
      ; maybe_set_fraction None
      ]
  | Some
      { year
      ; month = month_value
      ; day = day_value
      ; hour
      ; minute = minute_value
      ; second = second_value
      ; fraction = fraction_value
      } ->
    Effect.Many
      [ set_spinbutton' yyyy (Some (Int.to_string year))
      ; set_spinbutton' month (Some (Int.to_string month_value))
      ; set_spinbutton' day (Some (Int.to_string day_value))
      ; set_spinbutton' hh (Some (Int.to_string hour))
      ; set_spinbutton' minute (Some (Int.to_string minute_value))
      ; maybe_set_second (Some (Int.to_string second_value))
      ; maybe_set_fraction fraction_value
      ]
;;

let unparse_datetime ~format ~zone spinbuttons (value : Time_ns.t option) : unit Effect.t =
  match value with
  | None -> set_all_spinbuttons_from_parts spinbuttons None
  | Some value ->
    let date, ofday = Time_ns.to_date_ofday value ~zone in
    let ofday_parts = Time_ns.Ofday.to_parts ofday in
    let { Time_ns.Span.Parts.hr; min; sec; _ } = ofday_parts in
    let fraction =
      Option.map (Format.precision format) ~f:(fun precision ->
        zero_pad
          ~width:(Precision.digits precision)
          (Int.to_string (Precision.of_parts precision ofday_parts)))
    in
    let parts =
      { year = Date.year date
      ; month = Date.month date |> Month.to_int
      ; day = Date.day date
      ; hour = hr
      ; minute = min
      ; second = (if Format.show_seconds format then sec else 0)
      ; fraction
      }
    in
    set_all_spinbuttons_from_parts spinbuttons (Some parts)
;;

let timezone_offset_suffix value ~zone =
  let { Time_ns.Span.Parts.sign; hr; min; sec; ms; us; ns } =
    Time_ns.utc_offset value ~zone |> Time_ns.Span.to_parts
  in
  let sign =
    match sign with
    | Sign.Neg -> "-"
    | Sign.Zero | Sign.Pos -> "+"
  in
  let hh_mm =
    [%string
      "%{sign}%{zero_pad ~width:2 (Int.to_string hr)}:%{zero_pad ~width:2 (Int.to_string \
       min)}"]
  in
  if sec = 0 && ms = 0 && us = 0 && ns = 0
  then hh_mm
  else [%string "%{hh_mm}:%{zero_pad ~width:2 (Int.to_string sec)}"]
;;

let local_datetime_to_string ~format ~separator ~zone value =
  let date, ofday = Time_ns.to_date_ofday value ~zone in
  let ofday_parts = Time_ns.Ofday.to_parts ofday in
  let { Time_ns.Span.Parts.hr; min; sec; _ } = ofday_parts in
  let date_string = Date.to_string date in
  let hh_mm =
    [%string
      "%{zero_pad ~width:2 (Int.to_string hr)}:%{zero_pad ~width:2 (Int.to_string min)}"]
  in
  if not (Format.show_seconds format)
  then [%string "%{date_string}%{separator}%{hh_mm}"]
  else (
    let hh_mm_ss = [%string "%{hh_mm}:%{zero_pad ~width:2 (Int.to_string sec)}"] in
    match Format.precision format with
    | None -> [%string "%{date_string}%{separator}%{hh_mm_ss}"]
    | Some precision ->
      let fraction =
        zero_pad
          ~width:(Precision.digits precision)
          (Int.to_string (Precision.of_parts precision ofday_parts))
      in
      [%string "%{date_string}%{separator}%{hh_mm_ss}.%{fraction}"])
;;

let datetime_to_clipboard_string ~format ~zone value =
  local_datetime_to_string ~format ~separator:"T" ~zone value
  ^ timezone_offset_suffix value ~zone
;;

let datetime_to_native_string ~format ~zone value =
  local_datetime_to_string ~format ~separator:"T" ~zone value
;;

let copy ~format ~zone ~set_clipboard_value ~prevent_default value =
  let is_selection_empty =
    (let open Js_of_ocaml in
     let%bind.Option window = Browser_expert.Global.window () in
     let%map.Option selection = window##.document##getSelection |> Js.Opt.to_option in
     selection##.isCollapsed |> Js.to_bool)
    |> Option.value ~default:false
  in
  match is_selection_empty, value with
  | true, Some v ->
    set_clipboard_value (datetime_to_clipboard_string ~format ~zone v);
    prevent_default ();
    true
  | false, _ | _, None -> false
;;

module Clipboard_event_result = struct
  type t =
    | Ignored
    | Set_value of Time_ns.t option
  [@@deriving sexp_of, equal, compare]
end

open Clipboard_event_result

let cut ~disabled ~format ~zone ~set_clipboard_value ~prevent_default value =
  if disabled
  then Ignored
  else (
    match copy ~format ~zone ~set_clipboard_value ~prevent_default value with
    | true -> Set_value None
    | false -> Ignored)
;;

let parse_local_datetime_string string =
  let string = String.strip string in
  let split =
    match String.lsplit2 string ~on:'T' with
    | Some split -> Some split
    | None -> String.lsplit2 string ~on:' '
  in
  let%bind.Option date_part, time_part = split in
  let%bind.Option year_raw, month_raw, day_raw =
    match String.split date_part ~on:'-' with
    | [ year_raw; month_raw; day_raw ] -> Some (year_raw, month_raw, day_raw)
    | _ -> None
  in
  let%bind.Option hour_raw, minute_raw, second_fraction_raw =
    match String.split time_part ~on:':' with
    | [ hour_raw; minute_raw ] -> Some (hour_raw, minute_raw, None)
    | [ hour_raw; minute_raw; second_fraction_raw ] ->
      Some (hour_raw, minute_raw, Some second_fraction_raw)
    | _ -> None
  in
  let second_raw, fraction =
    match second_fraction_raw with
    | None -> "0", None
    | Some second_fraction_raw ->
      (match String.lsplit2 second_fraction_raw ~on:'.' with
       | Some (second_raw, fraction_raw) -> second_raw, Some fraction_raw
       | None -> second_fraction_raw, None)
  in
  let%bind.Option year = Int.of_string_opt year_raw in
  let%bind.Option month = Int.of_string_opt month_raw in
  let%bind.Option day = Int.of_string_opt day_raw in
  let%bind.Option hour = Int.of_string_opt hour_raw in
  let%bind.Option minute = Int.of_string_opt minute_raw in
  let%bind.Option second = Int.of_string_opt second_raw in
  let%map.Option fraction =
    match fraction with
    | None -> Some None
    | Some fraction ->
      if String.for_all fraction ~f:Char.is_digit then Some (Some fraction) else None
  in
  { year; month; day; hour; minute; second; fraction }
;;

let normalize_fraction_for_precision precision fraction =
  let digits = Precision.digits precision in
  if String.length fraction >= digits
  then String.prefix fraction digits
  else fraction ^ String.make (digits - String.length fraction) '0'
;;

let normalize_local_datetime_parts_for_format ~format parts =
  match Format.precision format, parts.fraction with
  | None, _ -> { parts with fraction = None }
  | Some precision, None ->
    { parts with fraction = Some (String.make (Precision.digits precision) '0') }
  | Some precision, Some fraction ->
    { parts with fraction = Some (normalize_fraction_for_precision precision fraction) }
;;

let parse_local_datetime_string_to_time_ns ~zone ~prefer string =
  let string = String.strip string in
  match Option.try_with (fun () -> Time_ns.of_string_with_utc_offset string) with
  | Some value -> Some value
  | None ->
    let%bind.Option parts = parse_local_datetime_string string in
    let%bind.Option date, ofday = date_and_ofday_of_parts parts in
    time_ns_of_date_ofday ~zone ~prefer date ofday
;;

let paste ~disabled ~zone ~prefer ~clipboard_value ~prevent_default =
  if disabled
  then Ignored
  else (
    match parse_local_datetime_string_to_time_ns ~zone ~prefer clipboard_value with
    | Some v ->
      prevent_default ();
      Set_value (Some v)
    | None -> Ignored)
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
  ~reference_date
  ~(format : Format.t)
  ~(prefer : Timezone.Earlier_or_later.t)
  ~(spinbuttons : spinbuttons)
  ~id
  ~(value : Time_ns.t option)
  ~zone
  ()
  =
  let picker_icon =
    {%html|<Bonsai_web_icon.view ~size:%{`Em 1} ~icon:%{Lucide.calendar_clock} />|}
  in
  let is_segment_valid ~min ~max (spinbutton : Segmented_input.Segment_spinbutton.t) =
    match spinbutton.state.value with
    | None -> true
    | Some v ->
      let (_ : string), error = validate_numeric_range ~min ~max v in
      Option.is_none error
  in
  let is_int_in_range ~min ~max value =
    match Int.of_string_opt value with
    | Some n -> n >= min && n <= max
    | None -> false
  in
  let is_day_valid { yyyy; month; day; _ } =
    let days_in_month =
      let year =
        let%bind.Option y = yyyy.state.value in
        if is_int_in_range ~min:1 ~max:9999 y then Int.of_string_opt y else None
      in
      let month =
        let%bind.Option m = month.state.value in
        if is_int_in_range ~min:1 ~max:12 m
        then Int.of_string_opt m |> Option.bind ~f:Month.of_int
        else None
      in
      match Option.both year month with
      | Some (year, month) -> Date.days_in_month ~year ~month
      | None -> 31
    in
    is_segment_valid ~min:1 ~max:days_in_month day
  in
  let part_style ~is_valid (spinbutton : Segmented_input.Segment_spinbutton.t) =
    let is_placeholder = Option.is_none spinbutton.state.value in
    Style.part ~disabled ~is_valid ~is_placeholder size intent
  in
  let { yyyy; month; day; hh; minute; second; fraction } = spinbuttons in
  let year_valid = is_segment_valid ~min:1 ~max:9999 yyyy in
  let month_valid = is_segment_valid ~min:1 ~max:12 month in
  let day_valid = is_day_valid spinbuttons in
  let hour_valid = is_segment_valid ~min:0 ~max:23 hh in
  let minute_valid = is_segment_valid ~min:0 ~max:59 minute in
  let second_valid =
    match second with
    | Some second -> is_segment_valid ~min:0 ~max:59 second
    | None -> true
  in
  let fraction_valid =
    match fraction, Format.precision format with
    | None, None -> true
    | Some fraction, Some precision ->
      is_segment_valid ~min:0 ~max:(Precision.max_value precision) fraction
    | None, Some _ | Some _, None -> false
  in
  let all_required_segments_present =
    Option.is_some yyyy.state.value
    && Option.is_some month.state.value
    && Option.is_some day.state.value
    && Option.is_some hh.state.value
    && Option.is_some minute.state.value
    &&
    match second with
    | None -> true
    | Some second ->
      Option.is_some second.state.value
      &&
        (match fraction with
        | None -> true
        | Some fraction -> Option.is_some fraction.state.value)
  in
  let all_segments_valid =
    year_valid
    && month_valid
    && day_valid
    && hour_valid
    && minute_valid
    && second_valid
    && fraction_valid
  in
  let parsed_value = parse_datetime ~format ~zone ~prefer spinbuttons in
  let value_for_offset_suffix =
    Option.first_some
      (parse_datetime_preserving_matching_external_value
         ~format
         ~zone
         ~prefer
         ~external_value:value
         spinbuttons)
      (fallback_datetime_for_offset_suffix
         ~format
         ~zone
         ~prefer
         ~default_date:reference_date
         spinbuttons)
  in
  let datetime_invalid =
    all_required_segments_present && all_segments_valid && Option.is_none parsed_value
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
            font metrics leaking into the shadow DOM. We disable that here. */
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
      let value_string =
        Option.value_map value ~default:"" ~f:(datetime_to_native_string ~format ~zone)
      in
      let on_input =
        Attr.on_input (fun _event input_value ->
          let parts =
            if String.is_empty input_value
            then None
            else
              parse_local_datetime_string input_value
              |> Option.map ~f:(normalize_local_datetime_parts_for_format ~format)
          in
          set_all_spinbuttons_from_parts spinbuttons parts)
      in
      Some
        {%html|
          <input
            type="datetime-local"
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
             ~attrs:[ Style.picker_icon ~disabled ~size ~intent ]
             [ picker_icon ])
      , Some (Segmented_input.Hidden_element.content [ hidden_input ]) )
    | Some (_ : Vdom.Node.t) | None -> None, None
  in
  let handle_copy event =
    Js_of_ocaml.Js.Opt.case event##.clipboardData const_ignore (fun clipboard_data ->
      (* NB: We don't use [Bonsai_web_clipboard] in any of these keyboard handlers because
         the permissioning UX is potentially annoying and these old APIs still work inside
         keyboard event handlers call stacks. *)
      let set_clipboard_value v =
        let open Js_of_ocaml in
        clipboard_data##setData ~format:(Js.string "text/plain") ~data:(Js.string v)
      in
      let prevent_default () = event##preventDefault in
      let (_ : bool) = copy ~format ~zone ~set_clipboard_value ~prevent_default value in
      Effect.Ignore)
  in
  let handle_cut event =
    Js_of_ocaml.Js.Opt.case event##.clipboardData const_ignore (fun clipboard_data ->
      let set_clipboard_value v =
        let open Js_of_ocaml in
        clipboard_data##setData ~format:(Js.string "text/plain") ~data:(Js.string v)
      in
      let prevent_default () = event##preventDefault in
      match cut ~disabled ~format ~zone ~set_clipboard_value ~prevent_default value with
      | Set_value value ->
        set_all_spinbuttons_from_parts spinbuttons None
        |> Effect.bind ~f:(fun () -> unparse_datetime ~format ~zone spinbuttons value)
      | Ignored -> Effect.Ignore)
  in
  let handle_paste event =
    Js_of_ocaml.Js.Opt.case event##.clipboardData const_ignore (fun clipboard_data ->
      let clipboard_value =
        let open Js_of_ocaml in
        clipboard_data##getData ~format:(Js.string "text") |> Js.to_string
      in
      let prevent_default () = event##preventDefault in
      match paste ~disabled ~zone ~prefer ~clipboard_value ~prevent_default with
      | Set_value value -> unparse_datetime ~format ~zone spinbuttons value
      | Ignored -> Effect.Ignore)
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
  let on_click_prevent_default =
    Attr.on_click (fun event ->
      event##preventDefault;
      Effect.Ignore)
  in
  let delimiter ?(attrs = []) char =
    Segmented_input.Content.delimiter ~attrs:(Style.delimiter ~disabled :: attrs) ~char ()
  in
  let chip ?(attrs = []) text =
    let chip_size =
      match size with
      | `Xs | `Sm -> `Xs
      | `Md | `Lg -> `Sm
    in
    Segmented_input.Content.static
      ~attrs:
        ({%css|
           display: inline-block;
           height: 1lh;
           vertical-align: top;
         |}
         :: attrs)
      [ Skyline_chip_v2.view
          ~size:chip_size
          ~variant:Soft
          ~color:`Secondary
          ~attrs:
            [ Style.timezone_chip_text ~disabled
            ; {%css|
                font-family: inherit;
                font-weight: 400;
                line-height: 1;
                position: relative;
                top: 50%;
                transform: translateY(-50%);
                vertical-align: top;
              |}
            ]
          [ Vdom.Node.text text ]
      ]
  in
  let second_segments =
    match second with
    | None -> []
    | Some second ->
      [ delimiter ':'
      ; Segmented_input.Content.segment
          ~attrs:[ part_style ~is_valid:second_valid second ]
          ~segment:second
          ()
      ]
  in
  let fraction_segments =
    match fraction with
    | None -> []
    | Some fraction ->
      [ delimiter '.'
      ; Segmented_input.Content.segment
          ~attrs:[ part_style ~is_valid:fraction_valid fraction ]
          ~segment:fraction
          ()
      ]
  in
  let offset_suffix_segments =
    Option.value_map value_for_offset_suffix ~default:[] ~f:(fun value ->
      [ chip ~attrs:[ {%css|margin-left: 2px;|} ] (timezone_offset_suffix value ~zone) ])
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
        [ Classes.data_skyline_component "datetime-input"
        ; maybe_disabled_style
        ; label_forwarding_target
        ; Style.container ~disabled ~size ~intent
        ; Attr.many attrs
        ; on_click_prevent_default
        ; Attr.on_copy handle_copy
        ; Attr.on_cut handle_cut
        ; Attr.on_paste handle_paste
        ; Attr.on_keydown_js_of_ocaml handle_keydown
        ]
      ~disabled
      ?action_element
      ?hidden_element
      ([ Segmented_input.Content.segment
           ~attrs:[ part_style ~is_valid:year_valid yyyy ]
           ~segment:yyyy
           ()
       ; delimiter '-'
       ; Segmented_input.Content.segment
           ~attrs:[ part_style ~is_valid:month_valid month ]
           ~segment:month
           ()
       ; delimiter '-'
       ; Segmented_input.Content.segment
           ~attrs:[ part_style ~is_valid:day_valid day ]
           ~segment:day
           ()
       ; delimiter ~attrs:[ Style.date_time_delimiter_padding size ] 'T'
       ; Segmented_input.Content.segment
           ~attrs:[ part_style ~is_valid:hour_valid hh ]
           ~segment:hh
           ()
       ; delimiter ':'
       ; Segmented_input.Content.segment
           ~attrs:[ part_style ~is_valid:minute_valid minute ]
           ~segment:minute
           ()
       ]
       @ second_segments
       @ fraction_segments
       @ offset_suffix_segments)
  in
  let error =
    let invalid_parts =
      List.filter_opt
        [ (if not year_valid then Some "year" else None)
        ; (if not month_valid then Some "month" else None)
        ; (if not day_valid then Some "day" else None)
        ; (if not hour_valid then Some "hours" else None)
        ; (if not minute_valid then Some "minutes" else None)
        ; (if not second_valid then Some "seconds" else None)
        ; (if not fraction_valid
           then
             Some
               (Option.value_map
                  (Format.precision format)
                  ~default:"fraction"
                  ~f:Precision.aria_label)
           else None)
        ; (if datetime_invalid then Some "datetime" else None)
        ]
    in
    match invalid_parts with
    | [] -> Ok ()
    | parts -> Or_error.error_s [%message "Invalid datetime" (parts : string list)]
  in
  view, error
;;

module Controller = struct
  module State = struct
    type t = Time_ns.t option
  end

  type t =
    { format : Format.t
    ; zone : Timezone.t
    ; prefer : Timezone.Earlier_or_later.t
    ; reference_date : Date.t
    ; segmented_state : (spinbuttons, Time_ns.t) Segmented_input.State.t
    ; id : string
    }
  [@@deriving sexp_of]

  let format t = t.format
  let zone t = t.zone
  let prefer t = t.prefer
  let value t = t.segmented_state.value

  let create
    ?(format = Format.HH_MM)
    ?(prefer = Timezone.Earlier_or_later.Later)
    ?state
    ?reference_date
    ~zone
    (local_ graph)
    =
    let reference_date =
      Option.value_or_thunk reference_date ~default:(fun () -> Date.today ~zone)
    in
    let spinbuttons = create_spinbuttons ~format ~today:reference_date graph in
    let id = Bonsai.path_id graph in
    let external_value, external_set =
      Option.value_or_thunk state ~default:(fun () -> Bonsai.state_opt graph)
    in
    let interactive_value =
      let%arr spinbuttons and external_value in
      parse_datetime_preserving_matching_external_value
        ~format
        ~zone
        ~prefer
        ~external_value
        spinbuttons
    in
    let interactive_set =
      let%arr spinbuttons in
      fun value -> unparse_datetime ~format ~zone spinbuttons value
    in
    let () =
      Bonsai_extra.Mirror.mirror
        ~equal:[%equal: Time_ns.t option]
        ~store_value:external_value
        ~store_set:external_set
        ~interactive_value
        ~interactive_set
        graph
    in
    let%arr spinbuttons and external_value and id in
    let segmented_state : (spinbuttons, Time_ns.t) Segmented_input.State.t =
      { spinbuttons; value = external_value }
    in
    { format; zone; prefer; reference_date; segmented_state; id }
  ;;
end

let content ?test_selector ?attrs ~controller () =
  let { Controller.format; zone; prefer; reference_date; segmented_state; id } =
    controller
  in
  let spinbuttons = segmented_state.spinbuttons in
  let value = segmented_state.value in
  Skyline_field_v2.Content.make' (fun ~size ~intent ~disabled ->
    view_with_error
      ?test_selector
      ?attrs
      ~size
      ~intent
      ~disabled
      ~reference_date
      ~format
      ~prefer
      ~spinbuttons
      ~id
      ~value
      ~zone
      ())
;;

module For_docs = struct
  let ml_filepath = [%here].pos_fname
end

module For_testing = struct
  module Clipboard_event_result = Clipboard_event_result

  let copy = copy
  let cut = cut
  let paste = paste
  let timezone_offset_suffix = timezone_offset_suffix

  let date_and_ofday_of_parts ?fraction ~year ~month ~day ~hour ~minute ~second () =
    date_and_ofday_of_parts { year; month; day; hour; minute; second; fraction }
  ;;
end
