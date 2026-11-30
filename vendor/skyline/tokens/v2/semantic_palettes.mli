open! Core

(** Overrides for Skyline's semantic color palettes. *)

(** The 11 color stops of a palette, matching the Tailwind brightness scale. *)
module Stops : sig
  type t =
    { _50 : Css_data_type.Color.t
    ; _100 : Css_data_type.Color.t
    ; _200 : Css_data_type.Color.t
    ; _300 : Css_data_type.Color.t
    ; _400 : Css_data_type.Color.t
    ; _500 : Css_data_type.Color.t
    ; _600 : Css_data_type.Color.t
    ; _700 : Css_data_type.Color.t
    ; _800 : Css_data_type.Color.t
    ; _900 : Css_data_type.Color.t
    ; _950 : Css_data_type.Color.t
    }
  [@@deriving sexp_of, equal]

  (** Build stops from a Tailwind hue, e.g. [of_hue `blue]. *)
  val of_hue : Tailwind_colors.Hue.t -> t

  (** Returns the stop for [brightness]. *)
  val get : t -> Tailwind_colors.Brightness.t -> Css_data_type.Color.t
end

module For_tokens : sig
  (** Token definitions use CSS var-backed colors to allow for overrides, while providing
      [default] as the fallback if a palette is not overridden. *)
  val primary
    :  Tailwind_colors.Brightness.t
    -> default:Css_data_type.Color.With_var.t
    -> Css_data_type.Color.With_var.t
end

type t [@@deriving sexp_of, equal]

(** Builds a set of palette overrides. Omitted intents keep their default token colors. *)
val create : ?primary:Stops.t -> unit -> t

module Private : sig
  (** CSS vars to install for the given palette overrides. *)
  val to_css_vars : t -> (string * Css_data_type.Color.t) list

  (** Names of every CSS var that [to_css_vars] can produce, across all palettes. *)
  val all_css_var_names : string list
end
