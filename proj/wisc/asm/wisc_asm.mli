open! Core
open! Wisc

val assemble : string -> U16.t iarray

module For_testing : sig
  val run_parse : string -> Sexp.t Or_error.t
  val print_parser_shape : unit -> unit
end
