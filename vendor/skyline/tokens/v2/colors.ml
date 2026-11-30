open! Core
module Color = Css_data_type.Color
module Semantic_palettes = Semantic_palettes

module Vscode = struct
  module Stylesheet =
    (* Inject some global CSS variables that defines our color palette. Crucially, these
       variables are only properly defined if we're in a VSCode webview. *)
    [%css
    stylesheet
      ~dont_hash:
        [ (* VSCode gives us a limited color palette from which we must derive our other
             colors. *)
          "--vscode-editor-background"
        ; "--vscode-editor-foreground"
        ; "--vscode-button-background"
        ; "--vscode-button-hoverBackground"
        ; "--vscode-button-foreground"
        ; "--vscode-editorWarning-foreground"
        ]
      {|
        html {
          --vscode-bg-app: var(--vscode-editor-background);
          --vscode-bg-primary: var(--vscode-button-background);
          --vscode-bg-primary-hover: var(--vscode-button-hoverBackground);
          --vscode-bg-primary-active: color-mix(
            in oklch,
            var(--vscode-button-background),
            var(--vscode-editor-foreground) 10%
          );

          --vscode-bg-primary-ghost-hover: color-mix(
            in oklch,
            transparent,
            var(--vscode-button-background) 8%
          );
          --vscode-bg-primary-ghost-active: color-mix(
            in oklch,
            transparent,
            var(--vscode-button-background) 16%
          );

          --vscode-text-default: var(--vscode-editor-foreground);
          --vscode-text-primary: color-mix(
            in oklch,
            var(--vscode-button-background),
            var(--vscode-button-foreground) 20%
          );
          --vscode-text-on-filled-primary: var(--vscode-button-foreground);

          --vscode-text-warning: var(--vscode-editorWarning-foreground);
          --vscode-bg-warning-alt: color-mix(
            in oklch,
            var(--vscode-bg-app),
            var(--vscode-editorWarning-foreground) 20%
          );

          --vscode-bg-one: color-mix(
            in oklch,
            var(--vscode-bg-app),
            var(--vscode-text-default) 5%
          );
          --vscode-bg-two: color-mix(
            in oklch,
            var(--vscode-bg-app),
            var(--vscode-text-default) 15%
          );
          --vscode-bg-three: color-mix(
            in oklch,
            var(--vscode-bg-app),
            var(--vscode-text-default) 25%
          );
        }
      |}]

  let bg_app = Stylesheet.For_referencing.vscode_bg_app
  let bg_one = Stylesheet.For_referencing.vscode_bg_one
  let bg_two = Stylesheet.For_referencing.vscode_bg_two
  let bg_three = Stylesheet.For_referencing.vscode_bg_three
  let text_default = Stylesheet.For_referencing.vscode_text_default
  let text_primary = Stylesheet.For_referencing.vscode_text_primary
  let bg_primary = Stylesheet.For_referencing.vscode_bg_primary
  let bg_primary_hover = Stylesheet.For_referencing.vscode_bg_primary_hover
  let bg_primary_active = Stylesheet.For_referencing.vscode_bg_primary_active
  let bg_primary_ghost_hover = Stylesheet.For_referencing.vscode_bg_primary_ghost_hover
  let bg_primary_ghost_active = Stylesheet.For_referencing.vscode_bg_primary_ghost_active
  let text_on_filled_primary = Stylesheet.For_referencing.vscode_text_on_filled_primary
  let text_warning = Stylesheet.For_referencing.vscode_text_warning
  let bg_warning_alt = Stylesheet.For_referencing.vscode_bg_warning_alt
end

(* The actual color definitions, built as [Css_data_type.Color.With_var.t], for
   compatibility with [Css_values]. *)
module Css_values = struct
  type t = Color.With_var.t

  let with_vscode_override name color : t =
    `Var (Css_data_type.Custom_property_name.create_exn name, Some color)
  ;;

  let color ~light ~dark : t = `Light_dark (light, dark)

  (* [a] matches figma units, which is int percents. 16 means 16%. *)
  let alpha (color : [< t ]) a : t =
    let a = `Percent (Percent.of_percentage (Float.of_int a)) in
    Color.oklcha_relative ~l:`Relative ~c:`Relative ~h:`Relative ~a color
  ;;

  (* [oklch(from <color> l% c h)]: [color] with its lightness replaced. *)
  let lightness (color : [< t ]) l : t =
    Color.oklcha_relative
      ~l:(`Percent (Percent.of_percentage l))
      ~c:`Relative
      ~h:`Relative
      color
  ;;

  let transparent : t = `Transparent

  (* Literal palette colors. [l] and [c] match figma units, which are percents: [c] is a
     percentage of the maximum chroma 0.4. *)
  let oklch ~l ~c ~h : t =
    Color.oklcha
      ~l:(`Percent (Percent.of_percentage l))
      ~c:(`Percent (Percent.of_percentage c))
      ~h:(`Float h)
      ()
  ;;

  (* Use a [css_data_type] version of all relevant [Tailwind_colors]. *)
  let of_tailwind tailwind_color : t = Tailwind_colors.to_css_data_type tailwind_color
  let white = Tailwind_colors.white |> of_tailwind
  let amber100 = oklch ~l:96. ~c:11. ~h:95.62
  let amber300 = oklch ~l:77. ~c:31. ~h:49.
  let amber500 = oklch ~l:77. ~c:35. ~h:70.08
  let amber520 = oklch ~l:76. ~c:26. ~h:42.9
  let amber530 = oklch ~l:75. ~c:35. ~h:70.08
  let amber540 = oklch ~l:74. ~c:30. ~h:47.8
  let amber550 = oklch ~l:73. ~c:34. ~h:58.32
  let amber560 = oklch ~l:72. ~c:35. ~h:70.08
  let amber570 = oklch ~l:72. ~c:32. ~h:55.4
  let amber600 = oklch ~l:67. ~c:34. ~h:58.32
  let amber620 = oklch ~l:67. ~c:32. ~h:55.4
  let amber640 = oklch ~l:63. ~c:30. ~h:47.8
  let amber700 = oklch ~l:56. ~c:31. ~h:49.
  let amber720 = oklch ~l:53. ~c:26. ~h:42.9
  let amber950 = oklch ~l:30. ~c:15. ~h:95.62
  let blue100 = oklch ~l:93. ~c:6. ~h:255.59
  let blue400 = oklch ~l:67. ~c:40. ~h:259.81
  let blue500 = oklch ~l:62. ~c:40. ~h:259.81
  let blue600 = oklch ~l:55. ~c:46. ~h:262.88
  let blue700 = oklch ~l:49. ~c:46. ~h:264.38
  let blue800 = oklch ~l:42. ~c:38. ~h:265.64
  let blue950 = oklch ~l:30. ~c:10. ~h:255.59
  let gray50 = oklch ~l:99. ~c:0. ~h:0.
  let gray100 = oklch ~l:97. ~c:0. ~h:286.38
  let gray200 = oklch ~l:92. ~c:1. ~h:286.32
  let gray250 = oklch ~l:90. ~c:2. ~h:285.88
  let gray300 = oklch ~l:87. ~c:2. ~h:286.29
  let gray350 = oklch ~l:77. ~c:3. ~h:285.94
  let gray400 = oklch ~l:71. ~c:3. ~h:286.07
  let gray450 = oklch ~l:67. ~c:3. ~h:285.94
  let gray480 = oklch ~l:57. ~c:2. ~h:286.29
  let gray500 = oklch ~l:55. ~c:3. ~h:285.94
  let gray550 = oklch ~l:48. ~c:3. ~h:286.07
  let gray600 = oklch ~l:42. ~c:3. ~h:286.07
  let gray650 = oklch ~l:36. ~c:3. ~h:286.07
  let gray700 = oklch ~l:30. ~c:0. ~h:286.38
  let gray730 = oklch ~l:27. ~c:0. ~h:0.
  let gray740 = oklch ~l:26. ~c:0. ~h:286.38
  let gray760 = oklch ~l:24. ~c:0. ~h:0.
  let gray900 = oklch ~l:21. ~c:2. ~h:285.88
  let gray930 = oklch ~l:18. ~c:0. ~h:0.
  let gray950 = oklch ~l:16. ~c:0. ~h:0.
  let gray1000 = oklch ~l:0. ~c:2. ~h:286.29
  let green100 = oklch ~l:96. ~c:8. ~h:156.74
  let green300 = oklch ~l:75. ~c:28. ~h:150.07
  let green400 = oklch ~l:73. ~c:41. ~h:149.58
  let green500 = oklch ~l:72. ~c:41. ~h:149.58
  let green520 = oklch ~l:71. ~c:37. ~h:149.21
  let green540 = oklch ~l:71. ~c:41. ~h:149.58
  let green560 = oklch ~l:67. ~c:41. ~h:149.58
  let green570 = oklch ~l:66. ~c:23. ~h:145.5
  let green580 = oklch ~l:64. ~c:29. ~h:144.5
  let green600 = oklch ~l:63. ~c:37. ~h:149.21
  let green620 = oklch ~l:62. ~c:33. ~h:143.5
  let green640 = oklch ~l:58. ~c:33. ~h:143.5
  let green660 = oklch ~l:54. ~c:29. ~h:144.5
  let green700 = oklch ~l:53. ~c:28. ~h:150.07
  let green750 = oklch ~l:46. ~c:23. ~h:145.5
  let green950 = oklch ~l:30. ~c:12. ~h:156.74
  let red100 = oklch ~l:94. ~c:6. ~h:17.72
  let red300 = oklch ~l:73. ~c:40. ~h:27.52
  let red400 = oklch ~l:67. ~c:44. ~h:25.33
  let red420 = oklch ~l:67. ~c:46. ~h:27.32
  let red440 = oklch ~l:67. ~c:40. ~h:27.52
  let red460 = oklch ~l:65. ~c:44. ~h:25.33
  let red480 = oklch ~l:65. ~c:46. ~h:27.32
  let red500 = oklch ~l:64. ~c:44. ~h:25.33
  let red550 = oklch ~l:59. ~c:44. ~h:25.33
  let red600 = oklch ~l:58. ~c:46. ~h:27.32
  let red700 = oklch ~l:51. ~c:40. ~h:27.52
  let red950 = oklch ~l:30. ~c:10. ~h:17.72

  module Text = struct
    (* Base text colors. *)
    let default =
      color ~light:gray900 ~dark:gray250 |> with_vscode_override Vscode.text_default
    ;;

    let inverse = color ~light:white ~dark:gray900
    let link = color ~light:blue500 ~dark:blue400
    let secondary = color ~light:gray500 ~dark:gray450
    let disabled = color ~light:gray400 ~dark:gray600
    let input_placeholder = color ~light:gray400 ~dark:gray500

    let primary =
      color
        ~light:(Semantic_palettes.For_tokens.primary `_600 ~default:blue600)
        ~dark:
          (lightness (Semantic_palettes.For_tokens.primary `_600 ~default:blue600) 69.)
      |> with_vscode_override Vscode.text_primary
    ;;

    let danger = color ~light:red600 ~dark:red420
    let success = color ~light:green600 ~dark:green520

    let warning =
      color ~light:amber600 ~dark:amber550 |> with_vscode_override Vscode.text_warning
    ;;

    (* Text on filled. *)
    let on_filled_primary =
      color ~light:white ~dark:white |> with_vscode_override Vscode.text_on_filled_primary
    ;;

    let on_filled_secondary = default
    let on_filled_danger = on_filled_primary
    let on_filled_success = on_filled_primary
    let on_filled_warning = on_filled_primary

    (* Text on filled alt. *)
    let on_filled_alt_primary =
      color
        ~light:(Semantic_palettes.For_tokens.primary `_700 ~default:blue700)
        ~dark:
          (lightness (Semantic_palettes.For_tokens.primary `_700 ~default:blue700) 75.)
    ;;

    let on_filled_alt_secondary = secondary
    let on_filled_alt_danger = color ~light:red700 ~dark:red300
    let on_filled_alt_success = color ~light:green700 ~dark:green300
    let on_filled_alt_warning = color ~light:amber700 ~dark:amber300

    (* Text on soft / ghost. *)
    let on_soft_primary =
      color
        ~light:(Semantic_palettes.For_tokens.primary `_600 ~default:blue600)
        ~dark:
          (lightness (Semantic_palettes.For_tokens.primary `_600 ~default:blue600) 69.)
    ;;

    let on_soft_secondary = color ~light:gray900 ~dark:gray450
    let on_soft_danger = color ~light:red600 ~dark:red420
    let on_soft_success = color ~light:green600 ~dark:green520
    let on_soft_warning = color ~light:amber600 ~dark:amber550

    let of_intent : Skyline_intent.t -> t = function
      | `Primary -> primary
      | `Secondary -> secondary
      | `Danger -> danger
      | `Success -> success
      | `Warning -> warning
    ;;

    let of_intent_on_filled : Skyline_intent.t -> t = function
      | `Primary -> on_filled_primary
      | `Secondary -> on_filled_secondary
      | `Danger -> on_filled_danger
      | `Success -> on_filled_success
      | `Warning -> on_filled_warning
    ;;

    let of_intent_on_filled_alt : Skyline_intent.t -> t = function
      | `Primary -> on_filled_alt_primary
      | `Secondary -> on_filled_alt_secondary
      | `Danger -> on_filled_alt_danger
      | `Success -> on_filled_alt_success
      | `Warning -> on_filled_alt_warning
    ;;

    let of_intent_on_soft : Skyline_intent.t -> t = function
      | `Primary -> on_soft_primary
      | `Secondary -> on_soft_secondary
      | `Danger -> on_soft_danger
      | `Success -> on_soft_success
      | `Warning -> on_soft_warning
    ;;
  end

  module Shadow = struct
    (* Shadows. *)
    let default = color ~light:(alpha gray300 40) ~dark:(alpha gray1000 50)

    let primary =
      color
        ~light:(alpha (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 24)
        ~dark:
          (alpha
             (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 57.)
             32)
    ;;

    let danger = color ~light:(alpha red500 24) ~dark:(alpha red550 32)
    let success = color ~light:(alpha green500 24) ~dark:(alpha green560 32)
    let warning = color ~light:(alpha amber500 24) ~dark:(alpha amber560 32)

    let of_intent : Skyline_intent.t -> t = function
      | `Primary -> primary
      | `Secondary -> default
      | `Danger -> danger
      | `Success -> success
      | `Warning -> warning
    ;;
  end

  module Outline = struct
    let default_focus_visible = color ~light:(alpha gray300 40) ~dark:(alpha gray480 40)

    let primary_focus_visible =
      color
        ~light:(alpha (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 40)
        ~dark:
          (alpha
             (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 63.)
             40)
    ;;

    let danger_focus_visible = color ~light:(alpha red500 40) ~dark:(alpha red460 40)
    let success_focus_visible = color ~light:(alpha green500 40) ~dark:(alpha green540 40)
    let warning_focus_visible = color ~light:(alpha amber500 40) ~dark:(alpha amber530 40)

    let of_intent_focus_visible : Skyline_intent.t -> t = function
      | `Primary -> primary_focus_visible
      | `Secondary -> default_focus_visible
      | `Danger -> danger_focus_visible
      | `Success -> success_focus_visible
      | `Warning -> warning_focus_visible
    ;;
  end

  module Border = struct
    (* Border colors. *)
    let default = color ~light:(alpha gray900 16) ~dark:(alpha white 12)
    let default_alt = color ~light:(alpha gray900 32) ~dark:(alpha white 22)

    let primary =
      color
        ~light:(Semantic_palettes.For_tokens.primary `_500 ~default:blue500)
        ~dark:
          (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 63.)
    ;;

    let danger = color ~light:red500 ~dark:red460
    let success = color ~light:green500 ~dark:green540
    let warning = color ~light:amber500 ~dark:amber530

    let of_intent : Skyline_intent.t -> t = function
      | `Primary -> primary
      | `Secondary -> default
      | `Danger -> danger
      | `Success -> success
      | `Warning -> warning
    ;;
  end

  module Background = struct
    (* Background surface. *)
    let one = color ~light:white ~dark:gray930 |> with_vscode_override Vscode.bg_one
    let two = color ~light:gray50 ~dark:gray760 |> with_vscode_override Vscode.bg_two
    let three = color ~light:gray100 ~dark:gray700 |> with_vscode_override Vscode.bg_three
    let app = color ~light:gray50 ~dark:gray950 |> with_vscode_override Vscode.bg_app
    let input = color ~light:white ~dark:gray760
    let input_disabled = color ~light:gray100 ~dark:gray700
    let input_active = color ~light:white ~dark:gray730
    let code = color ~light:gray100 ~dark:gray700

    (* Background intents. *)
    let primary =
      color
        ~light:(Semantic_palettes.For_tokens.primary `_500 ~default:blue500)
        ~dark:
          (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 57.)
      |> with_vscode_override Vscode.bg_primary
    ;;

    let primary_hover =
      color
        ~light:(Semantic_palettes.For_tokens.primary `_600 ~default:blue600)
        ~dark:
          (lightness (Semantic_palettes.For_tokens.primary `_600 ~default:blue600) 63.)
      |> with_vscode_override Vscode.bg_primary_hover
    ;;

    let primary_active =
      color
        ~light:(Semantic_palettes.For_tokens.primary `_800 ~default:blue800)
        ~dark:
          (lightness (Semantic_palettes.For_tokens.primary `_800 ~default:blue800) 65.)
      |> with_vscode_override Vscode.bg_primary_active
    ;;

    let secondary = color ~light:gray200 ~dark:gray650
    let secondary_hover = color ~light:gray300 ~dark:gray600
    let secondary_active = color ~light:gray400 ~dark:gray550
    let danger = color ~light:red500 ~dark:red550
    let danger_hover = color ~light:red600 ~dark:red480
    let danger_active = color ~light:red700 ~dark:red440
    let success = color ~light:green620 ~dark:green640
    let success_hover = color ~light:green660 ~dark:green580
    let success_active = color ~light:green750 ~dark:green570
    let warning = color ~light:amber570 ~dark:amber620
    let warning_hover = color ~light:amber640 ~dark:amber540
    let warning_active = color ~light:amber720 ~dark:amber520

    (* Background alt intents. *)
    let primary_alt =
      color
        ~light:(Semantic_palettes.For_tokens.primary `_100 ~default:blue100)
        ~dark:
          (lightness (Semantic_palettes.For_tokens.primary `_950 ~default:blue950) 30.)
    ;;

    let secondary_alt = color ~light:gray100 ~dark:gray740
    let danger_alt = color ~light:red100 ~dark:red950
    let success_alt = color ~light:green100 ~dark:green950

    let warning_alt =
      color ~light:amber100 ~dark:amber950 |> with_vscode_override Vscode.bg_warning_alt
    ;;

    (* Background soft intents. *)
    let soft_primary =
      color
        ~light:(alpha (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 8)
        ~dark:
          (alpha
             (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 67.)
             8)
    ;;

    let soft_primary_hover =
      color
        ~light:(alpha (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 16)
        ~dark:
          (alpha
             (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 67.)
             16)
    ;;

    let soft_primary_active =
      color
        ~light:(alpha (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 32)
        ~dark:
          (alpha
             (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 67.)
             32)
    ;;

    let soft_secondary = color ~light:(alpha gray500 8) ~dark:(alpha gray350 8)
    let soft_secondary_hover = color ~light:(alpha gray500 16) ~dark:(alpha gray350 16)
    let soft_secondary_active = color ~light:(alpha gray500 32) ~dark:(alpha gray350 32)
    let soft_danger = color ~light:(alpha red500 8) ~dark:(alpha red400 8)
    let soft_danger_hover = color ~light:(alpha red500 16) ~dark:(alpha red400 16)
    let soft_danger_active = color ~light:(alpha red500 32) ~dark:(alpha red400 32)
    let soft_success = color ~light:(alpha green500 8) ~dark:(alpha green400 8)
    let soft_success_hover = color ~light:(alpha green500 16) ~dark:(alpha green400 16)
    let soft_success_active = color ~light:(alpha green500 32) ~dark:(alpha green400 32)
    let soft_warning = color ~light:(alpha amber500 8) ~dark:(alpha amber500 8)
    let soft_warning_hover = color ~light:(alpha amber500 16) ~dark:(alpha amber500 16)
    let soft_warning_active = color ~light:(alpha amber500 32) ~dark:(alpha amber500 32)

    (* Background ghost intents. *)
    let primary_ghost_hover =
      color
        ~light:(alpha (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 8)
        ~dark:
          (alpha
             (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 67.)
             12)
      |> with_vscode_override Vscode.bg_primary_ghost_hover
    ;;

    let primary_ghost_active =
      color
        ~light:(alpha (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 16)
        ~dark:
          (alpha
             (lightness (Semantic_palettes.For_tokens.primary `_500 ~default:blue500) 67.)
             16)
      |> with_vscode_override Vscode.bg_primary_ghost_active
    ;;

    let secondary_ghost_hover = color ~light:(alpha gray500 8) ~dark:(alpha gray350 12)
    let secondary_ghost_active = color ~light:(alpha gray500 16) ~dark:(alpha gray350 16)
    let danger_ghost_hover = color ~light:(alpha red500 8) ~dark:(alpha red400 12)
    let danger_ghost_active = color ~light:(alpha red500 16) ~dark:(alpha red400 16)
    let success_ghost_hover = color ~light:(alpha green500 8) ~dark:(alpha green400 12)
    let success_ghost_active = color ~light:(alpha green500 16) ~dark:(alpha green400 16)
    let warning_ghost_hover = color ~light:(alpha amber500 8) ~dark:(alpha amber500 12)
    let warning_ghost_active = color ~light:(alpha amber500 16) ~dark:(alpha amber500 16)

    let of_intent : Skyline_intent.t -> t = function
      | `Primary -> primary
      | `Secondary -> secondary
      | `Danger -> danger
      | `Success -> success
      | `Warning -> warning
    ;;

    let of_intent_alt : Skyline_intent.t -> t = function
      | `Primary -> primary_alt
      | `Secondary -> secondary_alt
      | `Danger -> danger_alt
      | `Success -> success_alt
      | `Warning -> warning_alt
    ;;

    let of_intent_hover : Skyline_intent.t -> t = function
      | `Primary -> primary_hover
      | `Secondary -> secondary_hover
      | `Danger -> danger_hover
      | `Success -> success_hover
      | `Warning -> warning_hover
    ;;

    let of_intent_active : Skyline_intent.t -> t = function
      | `Primary -> primary_active
      | `Secondary -> secondary_active
      | `Danger -> danger_active
      | `Success -> success_active
      | `Warning -> warning_active
    ;;

    let of_intent_soft : Skyline_intent.t -> t = function
      | `Primary -> soft_primary
      | `Secondary -> soft_secondary
      | `Danger -> soft_danger
      | `Success -> soft_success
      | `Warning -> soft_warning
    ;;

    let of_intent_soft_hover : Skyline_intent.t -> t = function
      | `Primary -> soft_primary_hover
      | `Secondary -> soft_secondary_hover
      | `Danger -> soft_danger_hover
      | `Success -> soft_success_hover
      | `Warning -> soft_warning_hover
    ;;

    let of_intent_soft_active : Skyline_intent.t -> t = function
      | `Primary -> soft_primary_active
      | `Secondary -> soft_secondary_active
      | `Danger -> soft_danger_active
      | `Success -> soft_success_active
      | `Warning -> soft_warning_active
    ;;

    let of_intent_ghost : Skyline_intent.t -> t = function
      | `Primary | `Secondary | `Danger | `Success | `Warning -> transparent
    ;;

    let of_intent_ghost_hover : Skyline_intent.t -> t = function
      | `Primary -> primary_ghost_hover
      | `Secondary -> secondary_ghost_hover
      | `Danger -> danger_ghost_hover
      | `Success -> success_ghost_hover
      | `Warning -> warning_ghost_hover
    ;;

    let of_intent_ghost_active : Skyline_intent.t -> t = function
      | `Primary -> primary_ghost_active
      | `Secondary -> secondary_ghost_active
      | `Danger -> danger_ghost_active
      | `Success -> success_ghost_active
      | `Warning -> warning_ghost_active
    ;;
  end
end

(* Everything below re-exports [Css_values] as the public [Css_gen] API. *)

(* [Name] just means a string literal. As a workaround, we can insert the [Css_data_type]
   value directly. *)
let to_css_gen (t : Css_values.t) : Css_gen.Color.t =
  `Name (Color.With_var.to_string_css t)
;;

let color ~light ~dark =
  Css_gen.Color.light_dark (light :> Css_gen.Color.t) (dark :> Css_gen.Color.t)
;;

let transparent = Css_values.transparent |> to_css_gen

module Text = struct
  (* Base text colors. *)
  let default = Css_values.Text.default |> to_css_gen
  let inverse = Css_values.Text.inverse |> to_css_gen
  let link = Css_values.Text.link |> to_css_gen
  let secondary = Css_values.Text.secondary |> to_css_gen
  let disabled = Css_values.Text.disabled |> to_css_gen
  let input_placeholder = Css_values.Text.input_placeholder |> to_css_gen
  let primary = Css_values.Text.primary |> to_css_gen
  let danger = Css_values.Text.danger |> to_css_gen
  let success = Css_values.Text.success |> to_css_gen
  let warning = Css_values.Text.warning |> to_css_gen

  (* Text on filled. *)
  let on_filled_primary = Css_values.Text.on_filled_primary |> to_css_gen
  let on_filled_secondary = Css_values.Text.on_filled_secondary |> to_css_gen
  let on_filled_danger = Css_values.Text.on_filled_danger |> to_css_gen
  let on_filled_success = Css_values.Text.on_filled_success |> to_css_gen
  let on_filled_warning = Css_values.Text.on_filled_warning |> to_css_gen

  (* Text on filled alt. *)
  let on_filled_alt_primary = Css_values.Text.on_filled_alt_primary |> to_css_gen
  let on_filled_alt_secondary = Css_values.Text.on_filled_alt_secondary |> to_css_gen
  let on_filled_alt_danger = Css_values.Text.on_filled_alt_danger |> to_css_gen
  let on_filled_alt_success = Css_values.Text.on_filled_alt_success |> to_css_gen
  let on_filled_alt_warning = Css_values.Text.on_filled_alt_warning |> to_css_gen

  (* Text on soft / ghost. *)
  let on_soft_primary = Css_values.Text.on_soft_primary |> to_css_gen
  let on_soft_secondary = Css_values.Text.on_soft_secondary |> to_css_gen
  let on_soft_danger = Css_values.Text.on_soft_danger |> to_css_gen
  let on_soft_success = Css_values.Text.on_soft_success |> to_css_gen
  let on_soft_warning = Css_values.Text.on_soft_warning |> to_css_gen
  let of_intent intent = Css_values.Text.of_intent intent |> to_css_gen

  let of_intent_on_filled intent =
    Css_values.Text.of_intent_on_filled intent |> to_css_gen
  ;;

  let of_intent_on_filled_alt intent =
    Css_values.Text.of_intent_on_filled_alt intent |> to_css_gen
  ;;

  let of_intent_on_soft intent = Css_values.Text.of_intent_on_soft intent |> to_css_gen
end

module Shadow = struct
  (* Shadows. *)
  let default = Css_values.Shadow.default |> to_css_gen
  let primary = Css_values.Shadow.primary |> to_css_gen
  let danger = Css_values.Shadow.danger |> to_css_gen
  let success = Css_values.Shadow.success |> to_css_gen
  let warning = Css_values.Shadow.warning |> to_css_gen
  let of_intent intent = Css_values.Shadow.of_intent intent |> to_css_gen
end

module Outline = struct
  let default_focus_visible = Css_values.Outline.default_focus_visible |> to_css_gen
  let primary_focus_visible = Css_values.Outline.primary_focus_visible |> to_css_gen
  let danger_focus_visible = Css_values.Outline.danger_focus_visible |> to_css_gen
  let success_focus_visible = Css_values.Outline.success_focus_visible |> to_css_gen
  let warning_focus_visible = Css_values.Outline.warning_focus_visible |> to_css_gen

  let of_intent_focus_visible intent =
    Css_values.Outline.of_intent_focus_visible intent |> to_css_gen
  ;;
end

module Border = struct
  (* Border colors. *)
  let default = Css_values.Border.default |> to_css_gen
  let default_alt = Css_values.Border.default_alt |> to_css_gen
  let primary = Css_values.Border.primary |> to_css_gen
  let danger = Css_values.Border.danger |> to_css_gen
  let success = Css_values.Border.success |> to_css_gen
  let warning = Css_values.Border.warning |> to_css_gen
  let of_intent intent = Css_values.Border.of_intent intent |> to_css_gen
end

module Background = struct
  (* Background surface. *)
  let one = Css_values.Background.one |> to_css_gen
  let two = Css_values.Background.two |> to_css_gen
  let three = Css_values.Background.three |> to_css_gen
  let app = Css_values.Background.app |> to_css_gen
  let input = Css_values.Background.input |> to_css_gen
  let input_disabled = Css_values.Background.input_disabled |> to_css_gen
  let input_active = Css_values.Background.input_active |> to_css_gen
  let code = Css_values.Background.code |> to_css_gen

  (* Background intents. *)
  let primary = Css_values.Background.primary |> to_css_gen
  let primary_hover = Css_values.Background.primary_hover |> to_css_gen
  let primary_active = Css_values.Background.primary_active |> to_css_gen
  let secondary = Css_values.Background.secondary |> to_css_gen
  let secondary_hover = Css_values.Background.secondary_hover |> to_css_gen
  let secondary_active = Css_values.Background.secondary_active |> to_css_gen
  let danger = Css_values.Background.danger |> to_css_gen
  let danger_hover = Css_values.Background.danger_hover |> to_css_gen
  let danger_active = Css_values.Background.danger_active |> to_css_gen
  let success = Css_values.Background.success |> to_css_gen
  let success_hover = Css_values.Background.success_hover |> to_css_gen
  let success_active = Css_values.Background.success_active |> to_css_gen
  let warning = Css_values.Background.warning |> to_css_gen
  let warning_hover = Css_values.Background.warning_hover |> to_css_gen
  let warning_active = Css_values.Background.warning_active |> to_css_gen

  (* Background alt intents. *)
  let primary_alt = Css_values.Background.primary_alt |> to_css_gen
  let secondary_alt = Css_values.Background.secondary_alt |> to_css_gen
  let danger_alt = Css_values.Background.danger_alt |> to_css_gen
  let success_alt = Css_values.Background.success_alt |> to_css_gen
  let warning_alt = Css_values.Background.warning_alt |> to_css_gen

  (* Background soft intents. *)
  let soft_primary = Css_values.Background.soft_primary |> to_css_gen
  let soft_primary_hover = Css_values.Background.soft_primary_hover |> to_css_gen
  let soft_primary_active = Css_values.Background.soft_primary_active |> to_css_gen
  let soft_secondary = Css_values.Background.soft_secondary |> to_css_gen
  let soft_secondary_hover = Css_values.Background.soft_secondary_hover |> to_css_gen
  let soft_secondary_active = Css_values.Background.soft_secondary_active |> to_css_gen
  let soft_danger = Css_values.Background.soft_danger |> to_css_gen
  let soft_danger_hover = Css_values.Background.soft_danger_hover |> to_css_gen
  let soft_danger_active = Css_values.Background.soft_danger_active |> to_css_gen
  let soft_success = Css_values.Background.soft_success |> to_css_gen
  let soft_success_hover = Css_values.Background.soft_success_hover |> to_css_gen
  let soft_success_active = Css_values.Background.soft_success_active |> to_css_gen
  let soft_warning = Css_values.Background.soft_warning |> to_css_gen
  let soft_warning_hover = Css_values.Background.soft_warning_hover |> to_css_gen
  let soft_warning_active = Css_values.Background.soft_warning_active |> to_css_gen

  (* Background ghost intents. *)
  let primary_ghost_hover = Css_values.Background.primary_ghost_hover |> to_css_gen
  let primary_ghost_active = Css_values.Background.primary_ghost_active |> to_css_gen
  let secondary_ghost_hover = Css_values.Background.secondary_ghost_hover |> to_css_gen
  let secondary_ghost_active = Css_values.Background.secondary_ghost_active |> to_css_gen
  let danger_ghost_hover = Css_values.Background.danger_ghost_hover |> to_css_gen
  let danger_ghost_active = Css_values.Background.danger_ghost_active |> to_css_gen
  let success_ghost_hover = Css_values.Background.success_ghost_hover |> to_css_gen
  let success_ghost_active = Css_values.Background.success_ghost_active |> to_css_gen
  let warning_ghost_hover = Css_values.Background.warning_ghost_hover |> to_css_gen
  let warning_ghost_active = Css_values.Background.warning_ghost_active |> to_css_gen
  let of_intent intent = Css_values.Background.of_intent intent |> to_css_gen
  let of_intent_alt intent = Css_values.Background.of_intent_alt intent |> to_css_gen
  let of_intent_hover intent = Css_values.Background.of_intent_hover intent |> to_css_gen

  let of_intent_active intent =
    Css_values.Background.of_intent_active intent |> to_css_gen
  ;;

  let of_intent_soft intent = Css_values.Background.of_intent_soft intent |> to_css_gen

  let of_intent_soft_hover intent =
    Css_values.Background.of_intent_soft_hover intent |> to_css_gen
  ;;

  let of_intent_soft_active intent =
    Css_values.Background.of_intent_soft_active intent |> to_css_gen
  ;;

  let of_intent_ghost intent = Css_values.Background.of_intent_ghost intent |> to_css_gen

  let of_intent_ghost_hover intent =
    Css_values.Background.of_intent_ghost_hover intent |> to_css_gen
  ;;

  let of_intent_ghost_active intent =
    Css_values.Background.of_intent_ghost_active intent |> to_css_gen
  ;;
end

module For_docs = struct
  let ml_filepath = [%here].pos_fname
end
