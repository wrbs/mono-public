open! Base

[%%template
[@@@kind_set.define
  s_kinds_non_void
  = ( base_or_null
    , bits8
    , bits16
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , word & value_or_null
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

[@@@kind_set.define s_kinds = (s_kinds_non_void, void)]

module Definitions = struct
  module type Raw_compare = sig @@ portable
    (** Compare two indices based on their raw representation. Such comparisons are almost
        always meaningless when used with indices to (or into) different types or into
        mixed blocks, but can be useful to compare two indices to a flat non-mixed-block
        like an array.

        On JSOO, these functions raise if they are used with indices that point into a
        nested structure, e.g. those represented by [(.foo.#bar)]. *)

    type ('a : value_or_null, 'b : any) t : bits64 mod everything

    val ( < )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) t -> ('c, 'd) t -> bool

    val ( <= )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) t -> ('c, 'd) t -> bool

    val ( > )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) t -> ('c, 'd) t -> bool

    val ( >= )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) t -> ('c, 'd) t -> bool

    val ( = )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) t -> ('c, 'd) t -> bool

    val ( <> )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) t -> ('c, 'd) t -> bool
  end

  module type Shared_i = sig @@ portable
    type i : any

    (** The index of a ['b] field within an ['a] block. *)
    type ('a : value_or_null, 'b : any) t : bits64 mod everything

    (** Interpret a block index as its raw bit representation. Note that the resulting
        integer is not always merely the offset in memory represented by the index, as the
        high bits are used to give mixed blocks special treatment. For more information,
        see [1].

        [1] https://github.com/oxcaml/oxcaml/blob/main/jane/doc/extensions/_03-unboxed-types/03-block-indices.md *)
    val to_raw_bits
      : ('a : value_or_null) ('b : any).
      Native_witness_kernel.t -> ('a, 'b) t -> i
    [@@zero_alloc]

    (** Interpret an integer as a block index. Unsafe because there is no guarantee that
        an ['a] contains a ['b] at the specified offset, or that mixed products are
        represented correctly. *)
    val unsafe_create
      : ('a : value_or_null) ('b : any).
      Native_witness_kernel.t -> i -> ('a, 'b) t
    [@@zero_alloc]

    (** [unsafe_advance] accepts a number of elements, [by], and advances the index past
        that many elements. Using it to advance past a field in a non-array-like data
        structure (e.g., a record) should be done with extreme care, and means you should
        also be matching on the mixed block version (in [Stdlib_upstream_compatible]).

        Unsafe because the resulting index may have incorrect type or mutability, or may
        point past the end of its base object. *)
    val%template unsafe_advance
      : ('a : value_or_null) ('b : k).
      ('a, 'b) t -> by:i -> ('a, 'b) t
    [@@zero_alloc] [@@kind k = s_kinds]

    (** [raw_array_distance ~from ~to_] represents the number of array elements between
        [from] and [to_] if [from] and [to_] are taken as offsets within the same OCaml
        block. [raw_array_distance] is related to {!unsafe_advance} by
        {[
          raw_array_distance ~from:idx ~to_:(unsafe_advance idx ~by:x) = x
        ]}
        When [raw_array_distance] is used to compute the difference between indices that
        are not related by [unsafe_advance], such as indices into different types or
        indices into non-homogenous types, the result may not be meaningful.

        We nevertheless permit the base types to differ because we use this function to
        compare indices whose base types are existential and whose equality it would be
        difficult to preserve.

        On JSOO, these functions raise if they are used with indices that point into a
        nested structure, e.g. those represented by [(.foo.#bar)]. *)
    val%template raw_array_distance
      : ('a : value_or_null) ('b : k) ('c : value_or_null).
      from:('a, 'b) t -> to_:('c, 'b) t -> i
    [@@zero_alloc] [@@kind k = s_kinds_non_void]

    module Raw_compare :
      Raw_compare with type ('a : value_or_null, 'b : any) t := ('a, 'b) t
  end

  module type Idx_i = sig @@ portable
    include Shared_i with type ('a : value_or_null, 'b : any) t = ('a, 'b) idx_mut

    (** Given a possibly-[Null] pointer to an ['a] block, read the ['b] field at the given
        index. In the case that the first argument is [Null], the index is treated as an
        absolute location in memory. *)
    external%template get
      : ('a : value_or_null) ('b : any).
      ('a[@local_opt]) @ v -> ('a, 'b) t -> ('b[@local_opt]) @ v
      = "%get_idx"
    [@@layout_poly] [@@mode v = (read_write, read)]

    (** Given a possibly-[Null] pointer to an ['a] block, write the ['b] field at the
        given index. In the case that the first argument is [Null], the index is treated
        as an absolute location in memory. *)
    external set
      : ('a : value_or_null) ('b : any).
      ('a[@local_opt]) @ write -> ('a, 'b) t -> 'b -> unit
      = "%set_idx"
    [@@layout_poly]
  end

  module type Idx_imm_i = sig @@ portable
    include Shared_i with type ('a : value_or_null, 'b : any) t := ('a, 'b) idx_imm

    (*_ Rebind because [Idx.Imm.t] is covariant in ['b]. *)

    (** The index of an immutable ['b] field within an ['a] block. *)
    type ('a : value_or_null, +'b : any) t = ('a, 'b) idx_imm

    (** Given a possibly-[Null] pointer to an ['a] block, read the ['b] field at the given
        index. In the case that the first argument is [Null], the index is treated as an
        absolute location in memory. *)
    external%template get
      : ('a : value_or_null) ('b : any).
      ('a[@local_opt]) @ v -> ('a, 'b) t -> ('b[@local_opt]) @ v
      = "%get_idx_imm"
    [@@layout_poly] [@@mode v = (read_write, read, write, immutable)]
  end
end

module type Idx = sig @@ portable
  (** [('a, 'b) Idx.Imm.t] and [('a, 'b) Idx.t] respectively represent immutable and
      mutable block indices. A _block index_ is the offset of some data within an OCaml
      block, such as a record or an array. ['a] represents the type of the block, while
      ['b] represents the type of the data within.

      One may obtain indices referring to particular fields of a record like so:
      {[
        type t = { foo : string; bar : mutable int }

        let foo () : (t, string) Idx.Imm.t = (.foo)
        let bar () : (t, int) Idx.t = (.bar)
      ]}

      One may obtain indices into an array using [unsafe_of_array_index].

      OxCaml's current representation of so-called _mixed blocks_ containing both
      scannable and unboxed data requires implicitly reordering record fields such that
      the scannable fields form a prefix of each block. Thus, fields containing _mixed
      products_, such as a [#(int * int64#)], may be split between the block's prefix and
      suffix, with a gap in the middle. To account for this, block indices referring to
      mixed products use 52 bits to represent the offset of the scannable part of the
      product within the block, and the remaining 12 bits to represent the gap between the
      scannable and unboxed parts of the product. However, block indices referring to
      all-scannable or all-unboxed data are free to use all 64 bits to represent the
      offset of the data within the block. *)

  open Definitions

  (** @inlined *)
  include Idx_i with type i := I64.t

  (** [unsafe_of_array_index i] creates a block index corresponding to the [i]th field of
      an ['a array]. It is "unsafe" because reading from arrays with the resulting index
      will not perform bounds checks. *)
  external unsafe_of_array_index
    : ('a : any mod non_float).
    I64.t -> ('a array, 'a) t
    @@ stateless
    = "%unsafe_array_idx_indexed_by_int64#"
  [@@layout_poly]

  module Imm : sig
    (** @inlined *)
    include Idx_imm_i with type i := I64.t

    (** [unsafe_of_iarray_index i] creates a block index corresponding to the [i]th field
        of an ['a iarray]. It is "unsafe" because reading from iarrays with the resulting
        index will not perform bounds checks. *)
    external unsafe_of_iarray_index
      : ('a : any mod non_float).
      I64.t -> ('a iarray, 'a) t
      @@ stateless
      = "%unsafe_array_idx_indexed_by_int64#"
    [@@layout_poly]
  end

  module Isize : sig
    (** @inlined *)
    include Idx_i with type i := Isize.t

    (** [unsafe_of_array_index i] creates a block index corresponding to the [i]th field
        of an ['a array]. It is "unsafe" because reading from arrays with the resulting
        index will not perform bounds checks. *)
    external unsafe_of_array_index
      : ('a : any mod non_float).
      Isize.t -> ('a array, 'a) t
      @@ stateless
      = "%unsafe_array_idx_indexed_by_nativeint#"
    [@@layout_poly]

    module Imm : sig
      (** @inlined *)
      include Idx_imm_i with type i := Isize.t

      (** [unsafe_of_iarray_index i] creates a block index corresponding to the [i]th
          field of an ['a iarray]. It is "unsafe" because reading from iarrays with the
          resulting index will not perform bounds checks. *)
      external unsafe_of_iarray_index
        : ('a : any mod non_float).
        Isize.t -> ('a iarray, 'a) t
        @@ stateless
        = "%unsafe_array_idx_indexed_by_nativeint#"
      [@@layout_poly]
    end
  end
end]
