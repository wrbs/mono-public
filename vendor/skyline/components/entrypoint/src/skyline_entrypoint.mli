open! Core
open! Bonsai_web

(** Install Skyline at the top level of this app.

    Note that installing Skyline sets page level globals so this should only be done once
    at the top of your app.

    - [?global_css] sets up a global css style. Defaults to [`Skyline_base_styles] that
      can be found in [lib/skyline/private/theme/base_styles.ml]
    - [?toast_position] defines where the [Skyline.Toast] component should show toasts.
      Defaults to [`Top_left]
    - [?theme] lets you switch between light and dark mainline themes. Defaults to [Light]
    - [?accent] is deprecated as it only affects [Skyline] V1 components.
    - [?palettes] overrides Skyline V2 semantic color token palettes. Defaults to no
      overrides.
    - Positional argument is your app's computation *)
val install
  :  ?global_css:[ `Skyline_css_reset | `Skyline_base_styles | `None ] Bonsai.t
  -> ?toast_position:[ `Bottom_left | `Bottom_right | `Top_left | `Top_right ] Bonsai.t
  -> ?theme:Skyline_theme_v1.Style.t Bonsai.t
  -> ?accent:Skyline_theme_v1.Accent.t Bonsai.t
  -> ?palettes:Skyline_tokens_v2.Colors.Semantic_palettes.t Bonsai.t
  -> (Bonsai.graph @ local -> Vdom.Node.t Bonsai.t)
  -> (Bonsai.graph @ local -> Vdom.Node.t Bonsai.t)

(** Provides the theme that best matches the user's browser settings. *)
val infer_theme_from_system : Bonsai.graph @ local -> Skyline_theme_v1.Style.t Bonsai.t

(** The currently installed Skyline theme. *)
val theme : Bonsai.graph @ local -> Skyline_theme_v1.Style.t Bonsai.t

(** The currently installed Skyline accent color. *)
val accent : Bonsai.graph @ local -> Skyline_theme_v1.Accent.t Bonsai.t

module For_bonsai_web_css_color_scheme : sig
  (** LocalStorage-backed state for apps using [Bonsai_web_css_color_scheme] with Skyline.

      [Skyline.Entrypoint] doesn't provide a color scheme setter by default, so we need
      this for interop with [Bonsai_web_css_color_scheme]. *)
  val state
    :  ?default:Bonsai_web_css_color_scheme.Requested_mode.t
    -> Bonsai.graph @ local
    -> Bonsai_web_css_color_scheme.Expert.State.t Bonsai.t
end
