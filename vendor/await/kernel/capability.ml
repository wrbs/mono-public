open! Base

[%%template
[@@@kind.default k = (value_or_null, value_or_null & value_or_null)]

type ('a : k) t =
  { capability : 'a @@ unyielding
  ; await : Await.t
  }
[@@deriving fields ~getters]]
