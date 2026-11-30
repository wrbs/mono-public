(* Useful if other ppxes want to expand into code using [let%mutable]. Referring to
   [Ppx_let_mutable.registered] in their expander guarantees this ppx is linked in and
   registered at expansion time. *)
val registered : unit
