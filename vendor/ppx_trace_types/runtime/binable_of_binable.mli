@@ portable

open Core

(** Like Binable.Of_binable_without_uuid *)

val create
  :  'b Bin_prot.Type_class.t
  -> to_binable:('a -> 'b)
  -> of_binable:('b -> 'a)
  -> (module Binable.S with type t = 'a)
