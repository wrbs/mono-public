open! Core

type 'a t = ('a, Problems.t) Result.t [@@deriving sexp_of]

val fail : Problems.Problem.t -> _ t

include Monad.S with type 'a t := 'a t
