open! Core
open! Bonsai_web
module View := Bonsai_web_legacy_view

val theme : Private_skyline_theme.Style.t -> View.Theme.t
