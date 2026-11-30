open! Core
open! Bonsai_web

(** A date-and-time input component for selecting local wall-clock datetimes and
    converting them to absolute [Time_ns.t] instants.

    This component renders separate date and time segments, supports keyboard navigation
    between those segments, validates invalid dates and DST gaps, and includes a hidden
    native [datetime-local] picker.

    Because [datetime-local] values are timezone-less while [Time_ns.t] values are
    absolute instants, [Controller.create] requires a [zone] used for both rendering and
    parsing. *)

(** The display format of the time portion. The date portion is always [YYYY-MM-DD]. *)
module Format : sig
  type t =
    | HH_MM (** Date plus hours and minutes, e.g. [2026-02-10T14:30+00:00]. *)
    | HH_MM_SS
    (** Date plus hours, minutes, and seconds, e.g. [2026-02-10T14:30:45+00:00]. *)
    | HH_MM_SS_ms
    (** Date plus time through milliseconds, e.g. [2026-02-10T14:30:45.123+00:00]. *)
    | HH_MM_SS_us
    (** Date plus time through microseconds, e.g. [2026-02-10T14:30:45.123456+00:00]. *)
    | HH_MM_SS_ns
    (** Date plus time through nanoseconds, e.g. [2026-02-10T14:30:45.123456789+00:00]. *)
  [@@deriving sexp_of, equal]
end

(** Manages internal state for the datetime input: spinbutton state machines for each
    segment, focus handles, and bidirectional sync with the caller's [Time_ns.t option]. *)
module Controller : sig
  module State : sig
    type t = Time_ns.t option
  end

  type t

  (** The format this controller was created with. *)
  val format : t -> Format.t

  (** The timezone used to convert between displayed wall-clock text and [Time_ns.t]. *)
  val zone : t -> Timezone.t

  (** The preference used for ambiguous fall-back wall-clock times. *)
  val prefer : t -> Timezone.Earlier_or_later.t

  (** The current parsed instant, or [None] if the segments are incomplete or invalid. *)
  val value : t -> State.t

  (** [create] sets up the datetime segments and bidirectional sync.

      Parameters:
      - [format] - the display format. Defaults to [HH_MM].
      - [prefer] - which instant to choose for ambiguous fall-back datetimes. Defaults to
        [Later].
      - [state] - the value/setter pair controlling the input. If not provided, internal
        state is created automatically.
      - [reference_date] - date used when the input needs a concrete date before the user
        has entered a complete datetime. Defaults to [Date.today ~zone].
      - [zone] - required timezone used to render and parse the controlled [Time_ns.t]. *)
  val create
    :  ?format:Format.t
    -> ?prefer:Timezone.Earlier_or_later.t
    -> ?state:State.t Bonsai.t * (State.t -> unit Effect.t) Bonsai.t
    -> ?reference_date:Date.t
    -> zone:Timezone.t
    -> Bonsai.graph @ local
    -> t Bonsai.t
end

(** [content] renders a datetime input designed for use inside [Skyline_field_v2.view],
    inheriting [size], [intent], and [disabled] from the parent field. *)
val content
  :  ?test_selector:Test_selector.t
  -> ?attrs:Vdom.Attr.t list
  -> controller:Controller.t
  -> unit
  -> Skyline_field_v2.Content.t

module For_docs : sig
  val ml_filepath : string
end

module For_testing : sig
  module Clipboard_event_result : sig
    type t =
      | Ignored
      | Set_value of Time_ns.t option
    [@@deriving sexp_of, equal, compare]
  end

  val copy
    :  format:Format.t
    -> zone:Timezone.t
    -> set_clipboard_value:(string -> unit)
    -> prevent_default:(unit -> unit)
    -> Time_ns.t option
    -> bool

  val cut
    :  disabled:bool
    -> format:Format.t
    -> zone:Timezone.t
    -> set_clipboard_value:(string -> unit)
    -> prevent_default:(unit -> unit)
    -> Time_ns.t option
    -> Clipboard_event_result.t

  val paste
    :  disabled:bool
    -> zone:Timezone.t
    -> prefer:Timezone.Earlier_or_later.t
    -> clipboard_value:string
    -> prevent_default:(unit -> unit)
    -> Clipboard_event_result.t

  val timezone_offset_suffix : Time_ns.t -> zone:Timezone.t -> string

  val date_and_ofday_of_parts
    :  ?fraction:string
    -> year:int
    -> month:int
    -> day:int
    -> hour:int
    -> minute:int
    -> second:int
    -> unit
    -> (Date.t * Time_ns.Ofday.t) option
end
