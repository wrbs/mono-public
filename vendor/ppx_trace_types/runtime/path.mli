@@ portable

open Core

(** A [t] is something that can be looked up in potentially any level of a dictionary. *)
type t [@@deriving compare ~localize, hash, sexp_of]

val for_all2 : 'a list -> t -> f:('a -> Key.t -> bool) -> bool List.Or_unequal_lengths.t
val empty : unit -> t
val cons : Key.t -> t -> t
val is_empty : t -> bool
val append : t -> t -> t
val rsplit2__slow : t -> (parent:t * Key.t) option
val lsplit2 : t -> (Key.t * rest:t) option
val rev : t -> t

include Comparable.S_plain with type t := t

val empty_set : unit -> Set.t
val to_string : t -> string
val parent : t -> t option

module Stable : sig
  module V1 : sig
    type nonrec t = t [@@deriving bin_io, compare ~localize, sexp]
  end
end
