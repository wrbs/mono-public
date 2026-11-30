(*$ Unboxed_indexing_cinaps.Array.generate Impl Array *)
external get
  : ('a : any mod separable).
  ('a array[@local_opt]) -> int -> 'a
  @@ portable
  = "%array_safe_get"
[@@layout_poly]

external set
  : ('a : any mod separable).
  ('a array[@local_opt]) -> int -> 'a -> unit
  @@ portable
  = "%array_safe_set"
[@@layout_poly]

external unsafe_get
  : ('a : any mod separable).
  ('a array[@local_opt]) -> int -> 'a
  @@ portable
  = "%array_unsafe_get"
[@@layout_poly]

external unsafe_set
  : ('a : any mod separable).
  ('a array[@local_opt]) -> int -> 'a -> unit
  @@ portable
  = "%array_unsafe_set"
[@@layout_poly]

module Indexed_by_int8 = struct
  external get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int8# -> 'a
    @@ portable
    = "%array_safe_get_indexed_by_int8#"
  [@@layout_poly]

  external set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int8# -> 'a -> unit
    @@ portable
    = "%array_safe_set_indexed_by_int8#"
  [@@layout_poly]

  external unsafe_get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int8# -> 'a
    @@ portable
    = "%array_unsafe_get_indexed_by_int8#"
  [@@layout_poly]

  external unsafe_set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int8# -> 'a -> unit
    @@ portable
    = "%array_unsafe_set_indexed_by_int8#"
  [@@layout_poly]
end

module Indexed_by_int16 = struct
  external get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int16# -> 'a
    @@ portable
    = "%array_safe_get_indexed_by_int16#"
  [@@layout_poly]

  external set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int16# -> 'a -> unit
    @@ portable
    = "%array_safe_set_indexed_by_int16#"
  [@@layout_poly]

  external unsafe_get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int16# -> 'a
    @@ portable
    = "%array_unsafe_get_indexed_by_int16#"
  [@@layout_poly]

  external unsafe_set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int16# -> 'a -> unit
    @@ portable
    = "%array_unsafe_set_indexed_by_int16#"
  [@@layout_poly]
end

module Indexed_by_int32 = struct
  external get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int32_u -> 'a
    @@ portable
    = "%array_safe_get_indexed_by_int32#"
  [@@layout_poly]

  external set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int32_u -> 'a -> unit
    @@ portable
    = "%array_safe_set_indexed_by_int32#"
  [@@layout_poly]

  external unsafe_get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int32_u -> 'a
    @@ portable
    = "%array_unsafe_get_indexed_by_int32#"
  [@@layout_poly]

  external unsafe_set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int32_u -> 'a -> unit
    @@ portable
    = "%array_unsafe_set_indexed_by_int32#"
  [@@layout_poly]
end

module Indexed_by_int64 = struct
  external get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int64_u -> 'a
    @@ portable
    = "%array_safe_get_indexed_by_int64#"
  [@@layout_poly]

  external set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int64_u -> 'a -> unit
    @@ portable
    = "%array_safe_set_indexed_by_int64#"
  [@@layout_poly]

  external unsafe_get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int64_u -> 'a
    @@ portable
    = "%array_unsafe_get_indexed_by_int64#"
  [@@layout_poly]

  external unsafe_set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> int64_u -> 'a -> unit
    @@ portable
    = "%array_unsafe_set_indexed_by_int64#"
  [@@layout_poly]
end

module Indexed_by_nativeint = struct
  external get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> nativeint_u -> 'a
    @@ portable
    = "%array_safe_get_indexed_by_nativeint#"
  [@@layout_poly]

  external set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> nativeint_u -> 'a -> unit
    @@ portable
    = "%array_safe_set_indexed_by_nativeint#"
  [@@layout_poly]

  external unsafe_get
    : ('a : any mod separable).
    ('a array[@local_opt]) -> nativeint_u -> 'a
    @@ portable
    = "%array_unsafe_get_indexed_by_nativeint#"
  [@@layout_poly]

  external unsafe_set
    : ('a : any mod separable).
    ('a array[@local_opt]) -> nativeint_u -> 'a -> unit
    @@ portable
    = "%array_unsafe_set_indexed_by_nativeint#"
  [@@layout_poly]
end
