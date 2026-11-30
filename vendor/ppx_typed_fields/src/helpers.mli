open Ppxlib

val ptyp_var_any : loc:location -> string -> core_type

(** Applies [functor_] to [args] one at a time, or returns [None] if [args] is empty. *)
val apply_functor : loc:location -> module_expr -> module_expr list -> module_expr option
