@@ portable

(* Basically a ['a option], but designed to reduce allocations.

   If we have a [local_ 'a t] that means that ['a] was allocated, but ['a option] was not
*)
open! Base

type 'a t

val none : _ t
val get_none : unit -> _ t
val return : 'a -> 'a t @ local
val map : 'a t @ local -> f:('a -> 'b) @ local -> 'b t @ local
val bind : 'a t @ local -> f:('a -> 'b t @ local) @ local -> 'b t @ local
val both : [ `both_would_allocate__use_bind_instead ]
val ( >>| ) : 'a t @ local -> ('a -> 'b) @ local -> 'b t @ local
val ( >>= ) : 'a t @ local -> ('a -> 'b t @ local) @ local -> 'b t @ local
val is_none : 'a t @ local -> bool
val unsafe_value : 'a t @ local -> 'a
val to_option : 'a t @ local -> 'a option

module Optional_syntax : sig
  module Optional_syntax : sig
    val is_none : 'a t @ local -> bool
    val unsafe_value : 'a t @ local -> 'a
  end
end

module Let_syntax : sig
  val return : 'a -> 'a t @ local

  module Let_syntax : sig
    val return : 'a -> 'a t @ local
    val map : 'a t @ local -> f:('a -> 'b) @ local -> 'b t @ local
    val bind : 'a t @ local -> f:('a -> 'b t @ local) @ local -> 'b t @ local
    val both : [ `both_would_allocate__use_bind_instead ]

    module Open_on_rhs : sig end
  end
end
