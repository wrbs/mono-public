open! Core
open! Ints

val baud : int
val escape_char : char
val escaped_escape : char
val reset_char : char

(** Log words go to the host as two bytes, high first. Unescaped bytes outside a reply are
    a log; during a multi-byte reply a log is sent after an escaped [log_char], which
    makes the next two unescaped bytes a log wherever they come. *)
val log_char : char

module Command_char : sig
  type t =
    | Write
    | Dump
    | Run
    | Break
    | Step
    | Trace
  [@@deriving enumerate]

  val to_char : t -> char
end
