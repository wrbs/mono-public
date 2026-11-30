open! Import

type t

val of_string : string -> t
val empty : t
val wrap : t -> expression -> expression
val wrap_module : t -> module_expr -> module_expr
