open! Core
open! Bonsai_term

(** The main pomodoro timer application *)
val app
  :  dimensions:Dimensions.t Bonsai.t
  -> Bonsai.graph @ local
  -> view:View.t Bonsai.t * handler:(Event.t -> Captured_or_ignored.t Effect.t) Bonsai.t

val command : Command.t
