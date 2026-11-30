@@ portable

[%%template:
[@@@kind_set.define
  s_kinds
  = ( base_or_null
    , bits8
    , bits16
    , void
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , word & value_or_null
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

val get : ('a : k mod external_ separable). unit -> Isize.t [@@kind k = s_kinds]]
