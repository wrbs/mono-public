[%%template
[@@@kind
  k
  = ( (value_or_null & bits64) & word
    , bits64 & word
    , base
    , value_or_null & base_or_null
    , bits16 )]

type ('a : k) t : immutable_data with 'a = Box of 'a
[@@kind k] [@@deriving sexp_of, quickcheck]

[@@@mode p = (nonportable, portable), u = (aliased, unique), v = (read_write, read)]

let box x = Box x [@exclave_if_stack a]
[@@kind k] [@@mode p = p, u = u, v = v] [@@alloc a = (heap, stack)]
;;

let unbox (Box x) = x [@@kind k] [@@mode l = (global, local), p = p, u = u, v = v]]
