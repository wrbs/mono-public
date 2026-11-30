open! Core

module Source : sig
  type t = Grace.Source.string_source =
    { name : string option
    ; content : string
    }
  [@@deriving compare, equal]
end

module Range : sig
  type t = private
    { start : int
    ; stop : int
    }
  [@@deriving sexp_of, compare, equal]

  val at : int -> t
  val between : int -> int -> t
  val join : t -> t -> t
end

type t =
  { src : Source.t
  ; range : Range.t
  }
[@@deriving sexp_of, compare, equal]

val create : Range.t -> src:Source.t -> t
val at : int -> src:Source.t -> t
val between : int -> int -> src:Source.t -> t
val join : t -> t -> t
val to_grace : t -> Grace.Range.t
