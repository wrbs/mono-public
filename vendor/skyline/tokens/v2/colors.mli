(** Skyline's semantic color tokens.

    Each module below also exposes [of_intent] functions, which pick a token for a
    [Skyline_intent.t] so that components parameterized over an intent (buttons, banners,
    and the like) do not have to match on it themselves. Not every intent has a token of
    its own: [`Secondary] falls back to the default token in [Shadow], [Outline], and
    [Border], and every intent is transparent in [Background.of_intent_ghost]. *)

open! Core
module Semantic_palettes = Semantic_palettes

val color : light:[< Css_gen.Color.t ] -> dark:[< Css_gen.Color.t ] -> Css_gen.Color.t

include Colors_intf.S with type color := Css_gen.Color.t

(** The tokens typed to be compatible with [Css_values] as opposed to [Css_gen]. *)
module Css_values : sig
  type t = Css_data_type.Color.With_var.t

  val color : light:t -> dark:t -> t

  (** Apply alpha to an existing color. [alpha color a] is [color] at [a]% opacity. *)
  val alpha : t -> int -> t

  include Colors_intf.S with type color := t
end

module For_docs : sig
  val ml_filepath : string
end
