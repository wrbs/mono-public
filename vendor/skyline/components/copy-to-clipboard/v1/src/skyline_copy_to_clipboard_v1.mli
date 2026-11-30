open! Core
open! Bonsai_web

type t =
  [ `Idle of unit Effect.t
  | `Copied
  ]

val icon_button
  :  ?test_selector:Test_selector.t
  -> ?tooltip:string Bonsai.t
  -> ?icon:Codicons.t
  -> ?intent:Skyline_theme_v1.Color.t
  -> text:string Bonsai.t
  -> Bonsai.graph @ local
  -> Vdom.Node.t Bonsai.t
