(** [install] sets the CSS vars overriding the Skyline V2 semantic color tokens for the
    given palettes. *)
val install : Skyline_tokens_v2.Colors.Semantic_palettes.t -> unit

(** [clear] removes all palette-override CSS vars, restoring the default token colors. *)
val clear : unit -> unit
