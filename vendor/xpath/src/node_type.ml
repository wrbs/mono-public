open! Core

type t =
  | Comment
  | Text
  | Processing_instruction
  | Node
[@@deriving
  sexp_of, compare ~localize, enumerate, variants, string ~capitalize:"kebab-case"]
