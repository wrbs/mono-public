@@ portable

open Core

(** The [Sexpable.Of_sexpable] functor catches exceptions in raised by [of_sexpable] and
    wraps them in [Of_sexp_error]. If [of_sexpable] also goes through
    [Sexpable.Of_sexpable], this can lead to nested exceptions that aren't informative.

    [Make] is just [Sexpable.Of_sexpable] but with the nesting removed. *)
module%template.portable Make
    (M : sig
       type t

       include Sexpable.S with type t := t
     end)
    (N : sig
       type t

       val to_sexpable : t -> M.t
       val of_sexpable : M.t -> t
     end) : Sexpable.S with type t := N.t

val create
  :  sexp_of_sexpable:('s -> Sexp.t)
  -> sexpable_of_sexp:(Sexp.t -> 's)
  -> of_sexpable:('s -> 'a)
  -> to_sexpable:('a -> 's)
  -> (module Sexpable.S with type t = 'a)
