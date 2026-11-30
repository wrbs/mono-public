open! Core

type t = unit
[@@deriving
  bin_io, compare ~localize, enumerate, equal ~localize, hash, sexp, sexp_grammar]

let serializer = Serializer.unit
let deserializer = Deserializer.unit
