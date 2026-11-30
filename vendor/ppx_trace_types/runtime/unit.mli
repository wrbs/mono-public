@@ portable

open! Core

type t = unit
[@@deriving
  bin_io, compare ~localize, enumerate, equal ~localize, hash, sexp, sexp_grammar]

val serializer : t Serializer.t
val deserializer : t Deserializer.t
