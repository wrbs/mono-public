open! Core

(** Render a human-readable time span. E.g. [5s] or [4min]. *)
val time_span_hum : Time_ns.Span.t -> string

(** Render a human-readable date. E.g. [20 Nov 2023]. *)
val date_hum : Time_ns.t -> string

(** Render a human-readable date and time. E.g. [20 Nov 2023 13:05]. *)
val date_time_hum : Time_ns.t -> string

(** Render a point in time. E.g. [in 5min], [3s ago], [5 Apr 2023]. *)
val time_hum : now:Time_ns.t -> Time_ns.t -> string
