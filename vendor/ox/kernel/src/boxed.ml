open! Base
include Ppx_box_lib.Boxed

module Tuple2 = struct
  type ('a : value_or_null, 'b : value_or_null) t = 'a * 'b [@@deriving box]
end

module Tuple3 = struct
  type ('a : value_or_null, 'b : value_or_null, 'c : value_or_null) t = 'a * 'b * 'c
  [@@deriving box]
end

module Tuple4 = struct
  type ('a : value_or_null, 'b : value_or_null, 'c : value_or_null, 'd : value_or_null) t =
    'a * 'b * 'c * 'd
  [@@deriving box]
end

module Tuple5 = struct
  type ('a : value_or_null
       , 'b : value_or_null
       , 'c : value_or_null
       , 'd : value_or_null
       , 'e : value_or_null)
       t =
    'a * 'b * 'c * 'd * 'e
  [@@deriving box]
end
