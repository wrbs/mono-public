open! Core

type 'a t = ('a, Problems.t) Result.t [@@deriving sexp_of]

let fail problem = Error (Problems.create problem)

(* Use special applicative auto-merge where relevant *)

include (
struct
  include Result
end :
  Monad.S with type 'a t := 'a t)

module App = Applicative.Make_using_map2 (struct
    type nonrec 'a t = 'a t

    let return = Result.return
    let map = `Custom Result.map

    let map2 t t' ~f =
      match t, t' with
      | Ok x, Ok y -> Ok (f x y)
      | Ok _, Error e | Error e, Ok _ -> Error e
      | Error e1, Error e2 -> Error (Problems.join e1 e2)
    ;;
  end)

include App

module Let_syntax = struct
  include Let_syntax

  module Let_syntax = struct
    include Let_syntax

    let both = App.both
  end
end
