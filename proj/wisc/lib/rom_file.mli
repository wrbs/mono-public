open! Core
open! Ints

module Section_data : sig
  type t = Ints.U16.t iarray

  include Hexdump.S with type t := t
end

module Section : sig
  type t =
    { start : U16.t
    ; data : Section_data.t
    }
  [@@deriving sexp_of]
end

type t = { sections : Section.t iarray } [@@deriving sexp_of, string]

val num_bytes : t -> int
val write : t -> f:(char -> unit) @ local -> unit
val read_exn : (unit -> char) @ local -> t
