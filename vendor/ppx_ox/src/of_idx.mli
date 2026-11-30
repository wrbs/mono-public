open! Import
include Common.Extension

(** [of_idx ~loc instance e ba uas] is the appropriate version of [of_idx] applied to [e]
    and the index literal [(ba uas...)], e.g. [Ppx_ox_runtime.Ptr.of_idx e (.a.#b)] *)
val of_idx
  :  loc:location
  -> Instance.t
  -> expression
  -> block_access
  -> unboxed_access list
  -> expression
