open Ox_kernel
module Idx = Idx
module Ptr = Ptr
module Addr = Addr
module Slice = Slice

external array_length
  : ('a : any mod separable).
  'a array @ immutable local -> int
  @@ stateless
  = "%array_length"
[@@layout_poly]

external iarray_length
  : ('a : any mod separable).
  'a iarray @ immutable local -> int
  @@ stateless
  = "%array_length"
[@@layout_poly]

let (check_bounds @ portable) ~i ~len = assert (I64.O.(i >= #0L && i < I64.of_int len))
