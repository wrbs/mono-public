open! Core

type 'a t = 'a * loc:Location.t [@@deriving sexp_of, compare, equal]

val with_hide_in_sexp : (unit -> 'a) @ local once -> 'a
val create : 'a -> loc:Location.t -> 'a t
val value : 'a t -> 'a
val loc : 'a t -> Location.t
val map : 'a t -> f:('a -> 'b) -> 'b t
val both : 'a t -> 'b t -> ('a * 'b) t
val bind : 'a t -> f:('a -> 'b t) -> 'b t

module Let_syntax : sig
  module Let_syntax : sig
    val map : 'a t -> f:('a -> 'b) -> 'b t
    val both : 'a t -> 'b t -> ('a * 'b) t
    val bind : 'a t -> f:('a -> 'b t) -> 'b t
  end
end
