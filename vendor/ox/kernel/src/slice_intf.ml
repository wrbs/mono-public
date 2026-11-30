open! Base
open Unboxed_datatypes

[%%template
[@@@kind_set.define
  s_kinds_non_void_non_value
  = ( base_non_value
    , bits8
    , bits16
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

[@@@kind_set.define
  s_kinds_non_void = (s_kinds_non_void_non_value, value_or_null, word & value_or_null)]

(* This set should remain in sync with [s_kinds] in [ptr_intf.ml]. *)
[@@@kind_set.define s_kinds = (s_kinds_non_void, void)]

module Definitions = struct
  module Bigarray_kind = struct
    (** Mapping between unboxed types and {!module:Bigarray} element kinds.

        Similar in spirit to {!type:Bigarray.kind}. *)
    type ('a : any, 'b : any) t =
      | I8 : (I8.t, Bigarray.int8_signed_elt) t
      | U8 : (U8.t, Bigarray.int8_unsigned_elt) t
      | I16 : (I16.t, Bigarray.int16_signed_elt) t
      | I32 : (I32.t, Bigarray.int32_elt) t
      | I64 : (I64.t, Bigarray.int64_elt) t
      | F32 : (F32.t, Bigarray.float32_elt) t
      | F64 : (F64.t, Bigarray.float64_elt) t
      | Isize : (Isize.t, Bigarray.nativeint_elt) t
      | Char : (char#, Bigarray.int8_unsigned_elt) t
  end

  [%%template
  [@@@mode.default (v, v') = ((read_write, read), (immutable, write))]

  module type [@kind ptr_kind = (value_or_null & bits64, bits64)] S_i = sig @@ portable
    type ('a : any) ptr : ptr_kind
    type ('a : any) addr : ptr_kind
    type i : any

    type ('a : any) t : (ptr_kind & word) mod everything with 'a ptr = private
      #{ ptr : 'a ptr
       ; len : Isize.t
       }

    type ('a : k) t = 'a t [@@kind k = (s_kinds_non_void_non_value, void)]

    (** [length t] is the number of contiguous ['a]s contained in [t]. *)
    val length : ('a : any). 'a t @ immutable local -> i
    [@@zero_alloc]

    (** [is_empty t = true] iff [length t = #0n]. *)
    val is_empty : ('a : any). 'a t @ immutable local -> bool
    [@@zero_alloc]

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

    (** A reference represents a single-element slice. *)
    val of_addr : ('a : any). 'a addr @ l v -> 'a t @ l v
    [@@zero_alloc]

    (** The pointer to the start of the slice. *)
    val ptr : ('a : any). 'a t @ l v -> 'a ptr @ l v
    [@@zero_alloc]

    (** [unsafe_of_ptr ptr ~len] creates a slice of [len] elements, starting at [ptr]. *)
    val unsafe_of_ptr : ('a : any). 'a ptr @ l v -> len:i -> 'a t @ l v
    [@@zero_alloc]

    [@@@kind.default k = s_kinds_non_void]

    (** Raises if [pos] or [len] are out-of-bounds. *)
    val sub : ('a : k). 'a t @ l v -> pos:i -> len:i -> 'a t @ l v
    [@@zero_alloc]

    (** Raises if [start] or [end_excl] are out-of-bounds. *)
    val slice : ('a : k). 'a t @ l v -> start:i -> end_excl:i -> 'a t @ l v
    [@@zero_alloc]

    (** Does not check that [pos] and [len] are in-bounds. *)
    val unsafe_sub : ('a : k). 'a t @ l v -> pos:i -> len:i -> 'a t @ l v
    [@@zero_alloc]

    (** Does not check that [start] and [end_excl] are in-bounds. *)
    val unsafe_slice : ('a : k). 'a t @ l v -> start:i -> end_excl:i -> 'a t @ l v
    [@@zero_alloc]

    (** Returns a slice to the first [len] elements of [t]. If [t] is shorter than [len],
        returns [t]. *)
    val prefix : ('a : k). 'a t @ l v -> len:i -> 'a t @ l v
    [@@zero_alloc]

    (** Returns a slice to all but the first [len] element of [t]. If [t] is shorter than
        [len], returns the empty slice. *)
    val drop_prefix : ('a : k). 'a t @ l v -> len:i -> 'a t @ l v
    [@@zero_alloc]

    (** [split_at t i = #(prefix t ~len:i, drop_prefix t ~len:i)]. *)
    val split_at : ('a : k). 'a t @ l v -> i -> #('a t * 'a t) @ l v
    [@@zero_alloc]

    (** Returns a slice to the last [len] elements of [t]. If [t] is shorter than [len],
        returns [t]. *)
    val suffix : ('a : k). 'a t @ l v -> len:i -> 'a t @ l v
    [@@zero_alloc]

    (** Returns a slice to all but the last [len] element of [t]. If [t] is shorter than
        [len], returns the empty slice. *)
    val drop_suffix : ('a : k). 'a t @ l v -> len:i -> 'a t @ l v
    [@@zero_alloc]

    (** [take_while t] is a slice to the longest prefix of [t] for which [f] is [true]
        element-wise. *)
    val take_while : ('a : k). 'a t @ l v -> f:('a addr @ l v -> bool) -> 'a t @ l v

    (** [drop_while t] is a slice to the suffix of [t] excluded by {!take_while}. *)
    val drop_while : ('a : k). 'a t @ l v -> f:('a addr @ l v -> bool) -> 'a t @ l v

    (** [split_while t = #(take_while t, drop_while t)] *)
    val split_while
      : ('a : k).
      'a t @ l v -> f:('a addr @ l v -> bool) -> #('a t * 'a t) @ l v]

    [%%template:
    [@@@kind.default k = s_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

    (** [addr_at t i] produces a reference to the [i]th element of [t], raising if [i] is
        out-of-bounds. *)
    val addr_at : ('a : k). 'a t @ l v -> i -> 'a addr @ l v
    [@@zero_alloc]

    (** [ptr_at t i] produces a pointer to the [i]th element of [t], without checking if
        [i] is in-bounds. *)
    val ptr_at : ('a : k). 'a t @ l v -> i -> 'a ptr @ l v
    [@@zero_alloc]]

    [%%template:
    [@@@kind.default k = s_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read, v, v')]

    (** [get t i] gets the [i]th element of [t], raising if [i] is out-of-bounds. *)
    val get : ('a : k). 'a t @ l v -> i -> 'a @ l v
    [@@zero_alloc]

    (** [unsafe_get t i] gets the [i]th element of [t], without checking [i] is in-bounds. *)
    val unsafe_get : ('a : k). 'a t @ l v -> i -> 'a @ l v
    [@@zero_alloc]]

    [%%template:
    [@@@kind.default k = s_kinds_non_void]
    [@@@mode.default l = (global, local), v = (read_write, read, v, v')]

    (** [split_first t] is analogous to matching on a [list]: if the slice is non-empty,
        it returns [Some] with the address of the first element of [t] and a new slice
        excluding that element, and [None] otherwise. *)
    val split_first
      : ('a : k).
      'a t @ l v
      -> (#('a addr * 'a t) Option_u.t[@kind (_ : (_ : ptr_kind & (ptr_kind & word)))])
         @ l v
    [@@zero_alloc]]

    [%%template:
    [@@@kind.default k = s_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read)]

    val compare
      : ('a : k).
      ('a @ l v -> 'a @ l v -> int) -> 'a t @ l v -> 'a t @ l v -> int

    val equal
      : ('a : k).
      ('a @ l v -> 'a @ l v -> bool) -> 'a t @ l v -> 'a t @ l v -> bool]

    [%%template:
    [@@@kind.default k = s_kinds_non_void]
    [@@@mode.default v = (read_write, read)]
    [@@@alloc.default a @ l = (heap @ global, stack @ local)]

    val sexp_of_t : ('a : k). ('a @ l v -> Sexp.t @ l) -> 'a t @ l v -> Sexp.t @ l]

    [%%template:
    [@@@kind.default ka = s_kinds_non_void]
    [@@@mode.default la = (global, local), v = (read_write, read, v, v')]

    val iter : ('a : ka). 'a t @ la v -> f:('a addr @ la v -> unit) @ local -> unit
    val iteri : ('a : ka). 'a t @ la v -> f:(i -> 'a addr @ la v -> unit) @ local -> unit

    val find
      : ('a : ka).
      'a t @ la v
      -> f:('a addr @ la v -> bool) @ local
      -> ('a addr Option_u.t[@kind ptr_kind]) @ la v

    val findi
      : ('a : ka).
      'a t @ la v
      -> f:(i -> 'a addr @ la v -> bool) @ local
      -> ('a addr Option_u.t[@kind ptr_kind]) @ la v]

    [%%template:
    [@@@kind.default ka = s_kinds_non_void]

    [@@@mode.default
      la = (global, local), lb = (global, local), v = (read_write, read, v, v')]

    [@@@kind.default kb = (ka, value_or_null)]

    val find_map
      : ('a : ka) ('b : kb).
      'a t @ la v
      -> f:('a addr @ la v -> ('b Option_u.t[@kind kb]) @ lb v) @ local
      -> ('b Option_u.t[@kind kb]) @ lb v

    val find_mapi
      : ('a : ka) ('b : kb).
      'a t @ la v
      -> f:(i -> 'a addr @ la v -> ('b Option_u.t[@kind kb]) @ lb v) @ local
      -> ('b Option_u.t[@kind kb]) @ lb v]

    [%%template:
    [@@@kind.default ka = s_kinds_non_void]

    [@@@mode.default
      la = (global, local), lb = (global, local), v = (read_write, read, v, v')]

    [@@@kind.default kb = (ka, value_or_null, word, bits64)]

    val fold
      : ('a : ka) ('b : kb).
      'a t @ la v
      -> init:'b @ lb
      -> f:('b @ lb -> 'a addr @ la v -> 'b @ lb) @ local
      -> 'b @ lb

    val foldi
      : ('a : ka) ('b : kb).
      'a t @ la v
      -> init:'b @ lb
      -> f:(i -> 'b @ lb -> 'a addr @ la v -> 'b @ lb) @ local
      -> 'b @ lb]

    [%%template:
    [@@@kind.default k = s_kinds_non_void]
    [@@@mode.default v = (read_write, read, v, v')]

    val exists : ('a : k). 'a t @ local v -> f:('a addr @ local v -> bool) @ local -> bool

    val existsi
      : ('a : k).
      'a t @ local v -> f:(i -> 'a addr @ local v -> bool) @ local -> bool

    val for_all
      : ('a : k).
      'a t @ local v -> f:('a addr @ local v -> bool) @ local -> bool

    val for_alli
      : ('a : k).
      'a t @ local v -> f:(i -> 'a addr @ local v -> bool) @ local -> bool

    val count : ('a : k). 'a t @ local v -> f:('a addr @ local v -> bool) @ local -> i

    val counti
      : ('a : k).
      'a t @ local v -> f:(i -> 'a addr @ local v -> bool) @ local -> i]
  end

  module type Generic_i = sig @@ portable
    include S_i [@kind value_or_null & bits64] [@mode v]

    type ('a : any) ext : bits64 & word

    (** The empty slice. *)
    val empty : ('a : any). unit -> 'a t [@@zero_alloc]

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

    (** Convert an external slice to a generic slice. *)
    val of_ext : ('a : any). 'a ext @ l v -> 'a t @ l v
    [@@zero_alloc]

    (** Convert an ['a t] into an ['a Ext.t] if it is trivial to do so.

        For ['a t]s created via {!of_ext}, {!with_bigarray1}, and {!with_bigstring} (or by
        {!sub}ing such a slice), [to_ext t] returns [Some t'] such that [of_ext t' === t].

        For other slices, [to_ext t] returns [None].

        N.B.:
        - It is possible to hold a [t] that points to external (not GC-managed) memory for
          which [to_ext t] is [None] (for example, if [t] was created by calling
          [of_array] on an OCaml array whose memory was [malloc]ed from C).
        - It is possible to hold a [t] that points to internal (GC-managed) memory for
          which [to_ext t] is [Some _] (for example, if [t] was created from a
          stack-allocated OCaml value by means of
          [Ox.Mem.Expert.of_ocaml_block_that_never_moves]).
        - [to_ext empty] is [Some Ext.empty] *)
    val to_ext
      : ('a : any).
      Native_witness_kernel.t
      -> 'a t @ l v
      -> ('a ext Option_u.t[@kind bits64 & word]) @ l v
    [@@zero_alloc]]
  end

  module type External_i = sig @@ portable
    include S_i [@kind bits64] [@mode v]

    (** The empty slice. *)
    val empty : ('a : any). Native_witness_kernel.t -> unit -> 'a t
    [@@zero_alloc]
  end]

  module type Mut_i = sig @@ portable
    type ('a : any) imm : any
    type ('a : any) t : any
    type i : any

    [%%template:
    [@@@kind.default k = s_kinds]

    (** [set t i x] sets the [i]th element of [t] to [x], raising if [i] is out-of-bounds. *)
    val set : ('a : k mod external64). 'a t @ local write -> i -> 'a -> unit
    [@@zero_alloc]

    (** [unsafe_set t i x] sets the [i]th element of [t] to [x], without checking [i] is
        in-bounds. *)
    val unsafe_set : ('a : k mod external64). 'a t @ local write -> i -> 'a -> unit
    [@@zero_alloc]

    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    (*_ [with_bigstring] is not declared here because its signature differs between
        [Slice] and [Slice.Ext]: see [Slice_i] and [Ext_i]. *)

    (** [with_bigarray1 arr ~f] calls [f] with a slice of [arr]'s backing memory, while
        ensuring that [arr] is kept alive for the duration of [f]. *)
    val with_bigarray1
      : ('a : any) ('b : any) ('c : k).
      Native_witness_kernel.t
      -> ('a, 'b) Bigarray_kind.t
      -> (_, 'b, _) Bigarray.Array1.t @ local v
      -> f:('a t @ local v -> 'c @ o u) @ local once
      -> 'c @ o u]

    [%%template:
    [@@@mode.default l = (global, local)]

    (** Convert an immutable slice to a mutable slice with read-only visibility. *)
    val of_imm : ('a : any). 'a imm @ l read -> 'a t @ l read
    [@@zero_alloc]]
  end

  module type Ext_i = sig
    type i : any

    (** Pointer to a mutable slice of unboxed ['a]s, guaranteed to be in external memory. *)
    type ('a : any) t : (bits64 & word) mod many stateless unyielding with 'a = private
      #{ ptr : 'a Ptr.Ext.t
       ; len : Isize.t
       }

    (** @inline *)
    include
      External_i
      [@mode read_write]
      with type ('a : any) ptr := 'a Ptr.Ext.t
       and type ('a : any) addr := 'a Addr.Ext.t
       and type ('a : any) t := 'a t
       and type i := i

    module Imm : sig
      (** Pointer to an immutable slice of unboxed ['a]s, guaranteed to be in external
          memory.

          The memory itself is impossible to mutate, except by [unique] overwriting at
          some point in the future. *)
      type (+'a : any) t : (bits64 & word) mod immutable many stateless unyielding with 'a =
        private
        #{ ptr : 'a Ptr.Ext.Imm.t
         ; len : Isize.t
         }

      (** @inline *)
      include
        External_i
        [@mode immutable]
        with type ('a : any) ptr := 'a Ptr.Ext.Imm.t
         and type ('a : any) addr := 'a Addr.Ext.Imm.t
         and type ('a : any) t := 'a t
         and type i := i
    end

    (** @inline *)
    include
      Mut_i
      with type ('a : any) imm := 'a Imm.t
       and type ('a : any) t := 'a t
       and type i := i

    [%%template:
    [@@@kind.default k = s_kinds]
    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    (** [with_bigstring b ~f] calls [f] with a slice of [b]'s backing memory, while
        ensuring that [b] is kept alive for the duration of [f].

        Unlike [Slice.with_bigstring], it is native-only: on non-native backends, a slice
        of a bigstring must carry the bigstring as the base value of its pointer, and
        external slices have no base value. *)
    val with_bigstring
      : ('a : k).
      Native_witness_kernel.t
      -> Base_bigstring.t @ local v
      -> f:(U8.t t @ local v -> 'a @ o u) @ local once
      -> 'a @ o u]
  end

  module With_i (I : sig
      type t : any
    end) =
  struct
    [%%template
    [@@@mode.default v = (read_write, immutable)]

    module type%template
      [@kind ptr_kind = (value_or_null & bits64, bits64)] [@mode v]
      S = sig
      include S_i [@kind ptr_kind] [@mode v] with type i := I.t (** @inline *)
    end

    module type Generic = sig
      include Generic_i [@mode v] with type i := I.t (** @inline *)
    end

    module type External = sig
      include External_i [@mode v] with type i := I.t (** @inline *)
    end]

    module type Mut = sig
      include Mut_i with type i := I.t (** @inline *)
    end
  end

  module type Slice_i = sig
    type i : any

    (** Pointer to a mutable slice of unboxed ['a]s, in either managed or external memory. *)
    type ('a : any)
         t :
         ((value_or_null & bits64) & word) mod many stateless unyielding with 'a =
      private
      #{ ptr : 'a Ptr.t
       ; len : Isize.t
       }

    (** @inline *)
    include
      Generic_i
      [@mode read_write]
      with type ('a : any) ptr := 'a Ptr.t
       and type ('a : any) addr := 'a Addr.t
       and type ('a : any) t := 'a t
       and type i := i

    module Imm : sig
      (** Pointer to an immutable slice of unboxed ['a]s, in either managed or external
          memory.

          The memory itself is impossible to mutate, except by [unique] overwriting at
          some point in the future. *)
      type (+'a : any)
           t :
           ((value_or_null & bits64) & word)
           mod immutable many stateless unyielding
           with 'a =
        private
        #{ ptr : 'a Ptr.Imm.t
         ; len : Isize.t
         }

      (** @inline *)
      include
        Generic_i
        [@mode immutable]
        with type ('a : any) ptr := 'a Ptr.Imm.t
         and type ('a : any) addr := 'a Addr.Imm.t
         and type ('a : any) t := 'a t
         and type i := i

      [%%template:
      [@@@mode.default l = (global, local)]

      (** [of_string s] produces a slice containing all the bytes in [s], excluding the
          null terminator. *)
      val of_string : string @ l -> U8.t t @ l
      [@@zero_alloc]

      [@@@mode.default v = (read_write, read, write, immutable)]

      (** [of_iarray a] produces a slice containing all the elements in [a]. *)
      val of_iarray : ('a : k mod non_float). 'a iarray @ l v -> 'a t @ l v
      [@@zero_alloc]
      [@@kind k = (base_or_null, bits8, bits16, value_or_null & value_or_null)]]
    end

    (** @inline *)
    include
      Mut_i
      with type ('a : any) imm := 'a Imm.t
       and type ('a : any) t := 'a t
       and type i := i

    [%%template:
    [@@@kind.default k = s_kinds]
    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    (** [with_bigstring b ~f] calls [f] with a slice of [b]'s backing memory, while
        ensuring that [b] is kept alive for the duration of [f].

        Unlike [with_bigarray1] (and unlike [Ext.with_bigstring]), it is supported on
        JSOO: on non-native backends, the slice supplied to [f] carries the bigstring as
        the base value of its pointer, and reads/writes through it use the bigarray
        accessors. *)
    val with_bigstring
      : ('a : k).
      Base_bigstring.t @ local v
      -> f:(U8.t t @ local v -> 'a @ o u) @ local once
      -> 'a @ o u]

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    (** [of_bytes b] produces a slice containing all the bytes in [b], excluding the null
        terminator. *)
    val of_bytes : bytes @ l v -> U8.t t @ l v
    [@@zero_alloc]

    (** [of_array a] produces a slice containing all the elements in [a]. *)
    val of_array : ('a : k mod non_float). 'a array @ l v -> 'a t @ l v
    [@@zero_alloc]
    [@@kind k = (base_or_null, bits8, bits16, value_or_null & value_or_null)]]

    [%%template:
    [@@@kind.default k = (s_kinds, value_or_null mod external64)]

    (** [modify t i x] sets the [i]th element of [t] to [x], raising if [i] is
        out-of-bounds. Incurs [caml_modify_local] if ['a : value_or_null]. *)
    val modify : ('a : k). 'a t @ local write -> i -> 'a -> unit
    [@@zero_alloc]

    (** [unsafe_modify t i x] sets the [i]th element of [t] to [x], without checking [i]
        is in-bounds. Incurs [caml_modify_local] if ['a : value_or_null]. *)
    val unsafe_modify : ('a : k). 'a t @ local write -> i -> 'a -> unit
    [@@zero_alloc]]
  end
end

module type Slice = sig @@ portable
  (** ['a Slice.Imm.t] and ['a Slice.t] respectively represent immutable and mutable
      contiguous sequences of unboxed ['a]s, in either managed or external memory. They
      are fundamentally a {!Ptr.Imm} or {!Ptr} paired with a length (in elements rather
      than bytes). This makes them suitable for representing a variety of cases, whether a
      sequence of [w8]s (bytes) backed by a [string], [bytes], or [Bigstring.t], or a
      sequence of [i64]s backed by an [iarray] or [array].

      We use the modes [read_write], [read], and [immutable] to track what visibility a
      slice has to some memory. Because modes are deep, values read out of of a
      ['a Slice.Imm.t] or ['a Slice.t] must have the same visibility as the slice itself.
      Furthermore, one must have [read_write] visibility to a [Slice.t] to write through
      it. This interface currently does not support ['a Slice.t @ immutable], because one
      could neither read nor write through it.

      We use the [global] and [local] modes to track the locality of a slice, allowing us
      to refer to stack-allocated objects.

      It is always safe to convert an ['a Slice.Imm.t] to an ['a Slice.t @ read], since
      this "forgets" that the backing memory is immutable, but does not itself permit
      mutation. This can be accomplished via the [of_imm] function below. In general,
      library authors dealing with read-only slices should prefer to produce
      ['a Slice.Imm.t]s in covariant positions (when possible) and accept
      ['a Slice.t @ read]s in contravariant positions. Be careful demanding an
      ['a Slice.Imm.t] as an argument to your API, unless you absolutely need to know that
      _no one_ may mutate the memory!

      Most users of slices should read or write elements via safe {!Addr}s, which can be
      obtained via functions such as [addr_at]. See the {!Addr} documentation for an
      example of using slices to implement safe [get] and [set] functions for [array] and
      [iarray]. *)

  open Definitions
  module Bigarray_kind = Bigarray_kind

  (** @inline *)
  include module type of struct
    include With_i (I64) (** @inline *)
  end

  module Ext : sig
    include Ext_i with type i := I64.t (** @inline *)
  end

  (** @inline *)
  include
    Slice_i
    with type ('a : any) ext := 'a Ext.t
     and type ('a : any) Imm.ext := 'a Ext.Imm.t
     and type i := I64.t

  module Isize : sig
    module Bigarray_kind = Bigarray_kind

    (** @inline *)
    include module type of struct
      include With_i (Isize) (** @inline *)
    end

    module Ext : sig
      (** @inline *)
      include
        Ext_i
        with type ('a : any) t = 'a Ext.t
         and type (+'a : any) Imm.t = 'a Ext.Imm.t
         and type i := Isize.t
    end

    include
      Slice_i
      with type ('a : any) t = 'a t
       and type (+'a : any) Imm.t = 'a Imm.t
       and type ('a : any) ext := 'a Ext.t
       and type (+'a : any) Imm.ext := 'a Ext.Imm.t
       and type i := Isize.t
  end
end]
