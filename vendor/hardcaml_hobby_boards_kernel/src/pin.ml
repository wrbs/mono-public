open Base

type t =
  { name : string
  ; loc : string
  ; iostandard : Iostandard.t
  ; pullup : bool [@sexp.bool] (** enable the pad's weak pull-up (e.g. open-drain buses) *)
  }
[@@deriving sexp]
