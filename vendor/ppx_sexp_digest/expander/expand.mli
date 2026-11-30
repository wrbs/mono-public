(** Code-writing function called by the sexp_digest rewriter *)

open Ppxlib

val expand : ctxt:Expansion_context.Extension.t -> core_type -> expression
