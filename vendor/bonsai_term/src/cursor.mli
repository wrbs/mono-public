open! Core

module Kind : sig
  type t = Types.Cursor.Kind.t =
    | Default
    | Bar
    | Bar_blinking
    | Block
    | Block_blinking
    | Underline
    | Underline_blinking
  [@@deriving sexp_of, equal]
end

type t = Types.Cursor.t =
  { position : Geom.Position.t
  ; kind : Kind.t
  }
[@@deriving sexp_of, equal]

val set_cursor_position : Bonsai.graph @ local -> (t option -> unit Ui_effect.t) Bonsai.t

val register
  :  _ Term.t
  -> (Bonsai.graph @ local -> 'a Bonsai.t)
  -> Bonsai.graph @ local
  -> 'a Bonsai.t

module For_mock_tests : sig
  val register
    :  (Bonsai.graph @ local -> 'a Bonsai.t)
    -> Bonsai.graph @ local
    -> 'a Bonsai.t
end
