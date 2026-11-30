external get
  : ('a : any mod separable).
  'a array -> int
  @@ stateless
  = "%array_element_size_in_bytes"
[@@layout_poly]

[%%template
let[@inline] get (type a : k mod external_ separable) () =
  Isize.of_int (get ([||] : a array))
[@@kind
  k
  = ( base_or_null
    , bits8
    , bits16
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , word & value_or_null
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]
;;

let[@inline] [@kind void] get () = #0n]
