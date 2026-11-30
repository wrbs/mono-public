open! Core

(** The interface defining all color tokens. *)
module type S = sig
  type color

  val transparent : color

  module Text : sig
    (* Base text colors. *)
    val default : color
    val inverse : color
    val link : color
    val secondary : color
    val disabled : color
    val input_placeholder : color
    val primary : color
    val danger : color
    val success : color
    val warning : color

    (* Text on filled. *)
    val on_filled_primary : color
    val on_filled_secondary : color
    val on_filled_danger : color
    val on_filled_success : color
    val on_filled_warning : color

    (* Text on filled alt. *)
    val on_filled_alt_primary : color
    val on_filled_alt_secondary : color
    val on_filled_alt_danger : color
    val on_filled_alt_success : color
    val on_filled_alt_warning : color

    (* Text on soft / ghost. *)
    val on_soft_primary : color
    val on_soft_secondary : color
    val on_soft_danger : color
    val on_soft_success : color
    val on_soft_warning : color
    val of_intent : Skyline_intent.t -> color
    val of_intent_on_filled : Skyline_intent.t -> color
    val of_intent_on_filled_alt : Skyline_intent.t -> color
    val of_intent_on_soft : Skyline_intent.t -> color
  end

  module Shadow : sig
    (* Shadows. *)
    val default : color
    val primary : color
    val danger : color
    val success : color
    val warning : color
    val of_intent : Skyline_intent.t -> color
  end

  module Outline : sig
    val default_focus_visible : color
    val primary_focus_visible : color
    val danger_focus_visible : color
    val success_focus_visible : color
    val warning_focus_visible : color
    val of_intent_focus_visible : Skyline_intent.t -> color
  end

  module Border : sig
    (* Border colors. *)
    val default : color
    val default_alt : color
    val primary : color
    val danger : color
    val success : color
    val warning : color
    val of_intent : Skyline_intent.t -> color
  end

  module Background : sig
    (* Background surface. *)
    val one : color
    val two : color
    val three : color
    val app : color
    val input : color
    val input_disabled : color
    val input_active : color
    val code : color

    (* Background intents. *)
    val primary : color
    val primary_hover : color
    val primary_active : color
    val secondary : color
    val secondary_hover : color
    val secondary_active : color
    val danger : color
    val danger_hover : color
    val danger_active : color
    val success : color
    val success_hover : color
    val success_active : color
    val warning : color
    val warning_hover : color
    val warning_active : color

    (* Background alt intents. *)
    val primary_alt : color
    val secondary_alt : color
    val danger_alt : color
    val success_alt : color
    val warning_alt : color

    (* Background soft intents. *)
    val soft_primary : color
    val soft_primary_hover : color
    val soft_primary_active : color
    val soft_secondary : color
    val soft_secondary_hover : color
    val soft_secondary_active : color
    val soft_danger : color
    val soft_danger_hover : color
    val soft_danger_active : color
    val soft_success : color
    val soft_success_hover : color
    val soft_success_active : color
    val soft_warning : color
    val soft_warning_hover : color
    val soft_warning_active : color

    (* Background ghost intents. *)
    val primary_ghost_hover : color
    val primary_ghost_active : color
    val secondary_ghost_hover : color
    val secondary_ghost_active : color
    val danger_ghost_hover : color
    val danger_ghost_active : color
    val success_ghost_hover : color
    val success_ghost_active : color
    val warning_ghost_hover : color
    val warning_ghost_active : color
    val of_intent : Skyline_intent.t -> color
    val of_intent_alt : Skyline_intent.t -> color
    val of_intent_hover : Skyline_intent.t -> color
    val of_intent_active : Skyline_intent.t -> color
    val of_intent_soft : Skyline_intent.t -> color
    val of_intent_soft_hover : Skyline_intent.t -> color
    val of_intent_soft_active : Skyline_intent.t -> color
    val of_intent_ghost : Skyline_intent.t -> color
    val of_intent_ghost_hover : Skyline_intent.t -> color
    val of_intent_ghost_active : Skyline_intent.t -> color
  end
end
