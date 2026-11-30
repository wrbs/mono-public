open! Base
open Unboxed_datatypes

[%%template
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

module Definitions = struct
  [%%template
  [@@@mode.default (v, v') = ((read_write, read), (immutable, write))]

  module type [@kind ptr_kind = (value_or_null & bits64, bits64)] S_i = sig @@ portable
    type ('a : value_or_null, 'b : any) idx : bits64
    type ('a : any) t : ptr_kind
    type i : any

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

    (** Deepen an ['a] pointer to an interior ['b] pointer. For example, given nested
        unboxed record types:
        {[
          type b =
            #{ foo : i64
             ; bar : i64
             }

          type a =
            { mutable baz : b
            ; qux : b
            }
        ]}

        One can construct pointers to [baz] and [qux]:
        {[
          let baz a = Ptr.of_idx a (.baz)
          let qux a = Ptr.Imm.of_idx a (.qux)
        ]}

        And then deepen them to pointers to [foo] or [bar]:
        {[
          let foo b = Ptr.deepen b ~f:(fun b -> (.idx_mut(b).#foo))
          let bar b = Ptr.Imm.deepen b ~f:(fun b -> (.idx_imm(b).#bar))
        ]} *)
    val deepen
      : ('a : any) ('b : any).
      'a t @ l v
      -> f:(('c : value_or_null). ('c, 'a) idx -> ('c, 'b) idx) @ local once
      -> 'b t @ l v

    [@@@kind.default k = s_kinds]

    (** [advance] is intended for use with pointers into arrays (or array-like data
        structures, like [bytes] and [string]). It accepts a number of elements, [by], and
        advances the pointer past that many elements. Using it to advance past a field in
        a non-array-like data structure (e.g., a record) is not supported and the
        implementation is known to be incorrect in these cases. *)
    val advance : ('a : k). 'a t @ l v -> by:i -> 'a t @ l v
    [@@zero_alloc]]

    [%%template:
    [@@@kind.default k = s_kinds]

    (** [array_element_size_in_bytes t] is the size in bytes of one element of an array of
        the pointee type, including alignment and padding. In other words, [advance t ~by]
        advances [t] by [array_element_size_in_bytes t * by] bytes. *)
    val array_element_size_in_bytes : ('a : k). 'a t @ immutable local -> i
    [@@zero_alloc]]

    [%%template:
    [@@@mode.default v = (read_write, read, write, v)]

    (** Reinterpret a pointer to ['a] as a pointer to ['b], for arbitrary ['a] and ['b] of
        the same kind. Analogous to [Obj.magic]. *)
    external reinterpret_type
      : ('a : k) ('b : k).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      = "%identity"
    [@@kind k = s_kinds]

    (** Reinterpret a pointer to ['a] as a pointer to ['b], for arbitrary ['a] and ['b] of
        arbitrary kinds. Analogous to [Obj.magic Obj.magic].

        Using [reinterpret_kind] in code almost always signals a dependency on the precise
        memory representation of flat types. Since the representations will be different
        in JSOO and wasm-of-ocaml, we forbid [reinterpret_kind] in the web. *)
    val reinterpret_kind
      : ('a : any) ('b : any).
      Native_witness_kernel.t -> 'a t @ l v -> 'b t @ l v
    [@@mode v = v, l = (global, local)] [@@zero_alloc]]

    (** [is_null t] is true iff [t] represents the same pointer as [null ()]. On native,
        this is the same as testing whether [t] represents the address [0x0]. *)
    val is_null : ('a : any). 'a t @ immutable local -> bool
    [@@zero_alloc]

    module Destruct : sig
      (** Extract the block index part of a pointer. For [Ptr.t] and [Ptr.Imm.t], this is
          just the second of the two words. For [Ptr.Ext.t] and [Ptr.Ext.Imm.t], this is
          the pointer itself.

          This module purposefully does not provide access to the pointer base as well, as
          it is unsafe to use the accessor functions in the [Idx] module when the base is
          NULL (which can arise from [Ptr.of_ext]). *)

      type ('a : any) ptr := 'a t

      type ('a : any) t = T : ('a : any) ('b : value_or_null). ('b, 'a) idx -> 'a t
      [@@unboxed]

      val idx : ('a : any). 'a ptr @ immutable local -> 'a t
    end
  end

  (** Functions relating to pointers that may only point to external (not GC-managed)
      memory *)
  module type External_i = sig @@ portable
    type ('a : value_or_null, 'b : any) idx : bits64
    type ('a : any) t : bits64
    type i : any

    include
      S_i
      [@kind bits64] [@mode v]
      with type ('a : value_or_null, 'b : any) idx := ('a, 'b) idx
       and type ('a : any) t := 'a t
       and type i := i

    (** [equal_address a b] is true iff [a] and [b] represent the same address. *)
    val equal_address
      : ('a : any) ('b : any).
      'a t @ immutable local -> 'b t @ immutable local -> bool
    [@@zero_alloc]

    (** The null pointer. Represents the address [0x0]. *)
    val null : ('a : any). Native_witness_kernel.t -> 'a t
    [@@zero_alloc]

    (** Create a pointer from an arbitrary address. *)
    val create : ('a : any). Native_witness_kernel.t -> i -> 'a t
    [@@zero_alloc]

    (** [to_raw_address t] returns the address represented by [t]. It is the inverse of
        {!create}.

        NOTE WELL: [to_raw_address] can be used to bypass checks of safety properties
        embedded in the mode system. For example, it is possible to implement
        [unsafe_globalize] by writing [Ptr.Ext.create (Ptr.Ext.to_raw_address t)].

        If you find yourself reaching for [to_raw_address], it is probably a sign that
        there's something missing from the [Ptr.Ext] interface, and you should speak with
        the [Ox] reviewers. *)
    val to_raw_address : ('a : any). Native_witness_kernel.t -> 'a t @ local -> i
    [@@zero_alloc]
  end

  (** Functions relating to pointers that may point either to internal (GC-managed) or
      external (not GC-managed) memory *)
  module type Generic_i = sig @@ portable
    type i : any

    include S_i [@kind value_or_null & bits64] [@mode v] with type i := i

    type ('a : any) ext : bits64

    (** A placeholder pointer that cannot be safely dereferenced. On native, it represents
        the address [0x0]. *)
    val null : ('a : any). unit -> 'a t
    [@@zero_alloc]

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

    (** Convert an external pointer to a generic pointer. *)
    val of_ext : ('a : any). 'a ext @ l v -> 'a t @ l v
    [@@zero_alloc]

    (** Convert an ['a t] into an ['a Ext.t] if [value_or_null] base of the pointer is
        [Null].

        For ['a t]s created via {!null}, {!of_ext}, {!magic_with_bigarray1}, and
        {!with_bigstring} (or by {!advance}ing or {!deepen}ing such a pointer), [to_ext t]
        returns [Some t'] such that [of_ext t' = t].

        For other pointers, [to_ext t] returns [None].

        Note that neither "[to_ext t] returns [Some _]" nor "[t] points to external (not
        GC-managed) memory" implies the other. *)
    val to_ext
      : ('a : any).
      Native_witness_kernel.t -> 'a t @ l v -> ('a ext Option_u.t[@kind bits64]) @ l v
    [@@zero_alloc]

    (** Create a pointer from an OCaml block and an index within said block. *)
    val of_idx : ('a : value) ('b : any). 'a @ l v -> ('a, 'b) idx -> 'b t @ l v
    [@@zero_alloc]

    (** Produces a pointer from an arbitrary OCaml value. Does not check that the value is
        a block and not an immediate.

        Someday, we will have a type [('a : any) box] such that the equality [t = t# box]
        holds for any type [t], and then this function will have a signature more like:
        {[
          val unsafe_of_box : ('a : any). 'a box @ l v -> 'a t @ l v
        ]}

        [of_box] mimics this signature as best we can, witnessing the relationship between
        ['a box] and ['a] above via a [Boxed.t]. We also provide a native-only
        [reinterpret_value] version that returns a pointer to an arbitrary type.

        It would be arguably safer to return a [vnit t], but this would essentially always
        require the caller to [reinterpret_type] it anyway, so there is little benefit and
        a nontrivial ergonomic cost.

        This function is particularly useful for reading or writing an unboxed product
        inside a box. For example:
        {[
          type 'a t =
            { mutable fst : 'a
            ; mutable snd : 'a
            }

          let write t (u : t#) =
            (Ptr.unsafe_set [@kind value & value]) (Ptr.reinterpret_value t) u
          ;;

          module Imm = struct
            type 'a t =
              { fst : 'a
              ; snd : 'a
              }

            let read t : t# =
              (Ptr.Imm.unsafe_get [@kind value & value]) (Ptr.Imm.reinterpret_value t)
            ;;
          end
        ]} *)
    val reinterpret_value
      : ('a : value) ('b : any).
      Native_witness_kernel.t -> 'a @ l v -> 'b t @ l v
    [@@zero_alloc]

    (** Like [reinterpret_value], but the [Boxed.t] witness provides some minimal type
        safety guarantees.

        Because we don't track mutability information in the boxed witness or on a
        per-field basis when deepening block indices, this function can still create
        ill-permissioned pointers by e.g.:
        - Allowing a [Ptr.t] into an immutable block or an [Imm.Ptr.t] into a mutable
          block
        - Allowing an [Imm.Ptr.t] into an immutable block with mutable fields (that can
          then be deepened to the mutable fields) *)
    val of_box : ('a : value) ('b : any). ('a, 'b) Boxed.t -> 'a @ l v -> 'b t @ l v
    [@@zero_alloc]]
  end]

  module type Mut = sig @@ portable
    type ('a : any) imm : any
    type ('a : any) t : any

    [%%template:
    [@@@kind.default k = s_kinds]

    (** [unsafe_swap a b] swaps the values at [a] and [b]. A no-op if ['a : void]. *)
    val unsafe_swap : ('a : k mod external64). 'a t -> 'a t -> unit
    [@@zero_alloc]

    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    (** [magic_with_bigarray1 arr ~f] calls [f] with a pointer to [arr]'s backing memory,
        while ensuring that [arr] is kept alive for the duration of [f].

        The pointer supplied to [f] can have arbitrary type. To access a bigarray's
        backing memory in a typesafe way, see [Slice.with_bigarray1]. *)
    val magic_with_bigarray1
      : ('a : any) ('b : any) ('c : k).
      Native_witness_kernel.t
      -> (_, 'b, _) Bigarray.Array1.t @ local v
      -> f:('a t @ local v -> 'c @ o u) @ local once
      -> 'c @ o u]

    [%%template:
    [@@@mode.default l = (global, local)]

    (** Convert an immutable pointer to a mutable pointer with read-only visibility. *)
    val of_imm : ('a : any). 'a imm @ l read -> 'a t @ l read
    [@@zero_alloc]]
  end

  module type Ext_i = sig
    type i : any

    (** Pointer to a mutable unboxed ['a], guaranteed to be in external memory.

        Since these pointers are only sensible when running on a native backend, the
        JavaScript-friendly version of this library ([Ox_kernel]) requires that functions
        that create external pointers receive a [Native_witness_kernel.t] to guarantee the
        program is running on native. Functions that manipulate external pointers do not
        in general require a [Native_witness_kernel.t] explicitly. This is OK because they
        require an [Ext.t] or [Ext.Imm.t], and these could not have themselves been
        created without a [Native_witness_kernel.t] *)
    type ('a : any) t : bits64 mod many stateless unyielding with 'a @@ external_

    (** @inline *)
    include
      External_i
      [@mode read_write]
      with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
       and type ('a : any) t := 'a t
       and type i := i

    module Imm : sig
      (** Pointer to an immutable unboxed ['a], guaranteed to be in external memory.

          The memory itself is impossible to mutate, except by [unique] overwriting at
          some point in the future. *)
      type (+'a : any)
           t :
           bits64 mod immutable many stateless unyielding with 'a @@ external_

      (** @inline *)
      include
        External_i
        [@mode immutable]
        with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t
         and type ('a : any) t := 'a t
         and type i := i

      [%%template:
      [@@@mode.default v = (read_write, read, write, immutable)]

      (** [unsafe_get t] reads the location pointed to by [t]. A no-op if ['a : void]. *)
      external unsafe_get
        : ('a : any).
        ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
        = "%unsafe_get_ext_ptr_imm"
      [@@layout_poly]]
    end

    (** @inline *)
    include Mut with type ('a : any) t := 'a t and type ('a : any) imm := 'a Imm.t

    [%%template:
    [@@@kind.default k = s_kinds]
    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    (** [with_bigstring] is a special-case of [magic_with_bigarray1] for [bigstring]s.

        Unlike [Ptr.with_bigstring], it is native-only: on JSOO, a pointer into a
        bigstring must carry the bigstring as its base value, and external pointers have
        no base value. *)
    val with_bigstring
      : ('a : k).
      Native_witness_kernel.t
      -> Base_bigstring.t @ local v
      -> f:(U8.t t @ local v -> 'a @ o u) @ local once
      -> 'a @ o u]

    [%%template:
    [@@@mode.default v = (read_write, read)]

    (** [unsafe_get t] reads the location pointed to by [t]. A no-op if ['a : void]. *)
    external unsafe_get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      = "%unsafe_get_ext_ptr"
    [@@layout_poly]]

    (** [unsafe_set t x] writes [x] to the location pointed to by [t]. A no-op if
        ['a : void]. *)
    external unsafe_set
      : ('a : any mod external64).
      ('a t[@local_opt]) @ write -> 'a -> unit
      = "%unsafe_set_ext_ptr"
    [@@layout_poly]
  end

  module type Ptr_i = sig
    type i : any

    (** Pointer to a mutable unboxed ['a], in either managed or external memory. *)
    type ('a : any) t : (value_or_null & bits64) mod many stateless unyielding with 'a

    (** @inline *)
    include
      Generic_i
      [@mode read_write]
      with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
       and type ('a : any) t := 'a t
       and type i := i

    module Imm : sig
      (** Pointer to an immutable unboxed ['a], in either managed or external memory.

          The memory itself is impossible to mutate, except by [unique] overwriting at
          some point in the future. *)
      type (+'a : any)
           t :
           (value_or_null & bits64) mod immutable many stateless unyielding with 'a

      (** @inline *)
      include
        Generic_i
        [@mode immutable]
        with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t
         and type ('a : any) t := 'a t
         and type i := i

      [%%template:
      [@@@mode.default v = (read_write, read, write, immutable)]

      (** [unsafe_get t] reads the location pointed to by [t]. A no-op if ['a : void]. *)
      external unsafe_get
        : ('a : any).
        ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
        = "%unsafe_get_ptr_imm"
      [@@layout_poly]]
    end

    (** @inline *)
    include Mut with type ('a : any) t := 'a t and type ('a : any) imm := 'a Imm.t

    [%%template:
    [@@@mode.default l = (global, local)]

    (** [of_idx_imm obj idx] is shorthand for [of_imm (Imm.of_idx obj idx)]. *)
    val of_idx_imm : ('a : value) ('b : any). 'a @ l -> ('a, 'b) idx_imm -> 'b t @ l read
    [@@zero_alloc]]

    [%%template:
    [@@@kind.default k = s_kinds]
    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    (** [with_bigstring] is a special-case of [magic_with_bigarray1] for [bigstring]s.

        Unlike [magic_with_bigarray1] and [Ext.with_bigstring], it is supported on JSOO,
        where the pointer supplied to [f] carries the bigstring as its base value. *)
    val with_bigstring
      : ('a : k).
      Base_bigstring.t @ local v
      -> f:(U8.t t @ local v -> 'a @ o u) @ local once
      -> 'a @ o u]

    [%%template:
    [@@@mode.default v = (read_write, read)]

    (** [unsafe_get t] reads the location pointed to by [t]. A no-op if ['a : void]. *)
    external unsafe_get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      = "%unsafe_get_ptr"
    [@@layout_poly]]

    (** [unsafe_set t x] writes [x] to the location pointed to by [t]. A no-op if
        ['a : void]. *)
    external unsafe_set
      : ('a : any mod external64).
      ('a t[@local_opt]) @ write -> 'a -> unit
      = "%unsafe_set_ptr"
    [@@layout_poly]

    (** [unsafe_modify t x] writes [x] to the location pointed to by [t]. A no-op if
        ['a : void]. May incur [caml_modify] (or [caml_modify_local]) if
        ['a : value_or_null].

        Unlike [unsafe_set], which can only be used with types that cross externality,
        [unsafe_modify] can be used with internal types. However, the external restriction
        on [unsafe_set] guarantees that calls to [unsafe_set] never incur a [caml_modify]. *)
    external unsafe_modify
      : ('a : any).
      ('a t[@local_opt]) @ write -> 'a -> unit
      = "%unsafe_set_ptr"
    [@@layout_poly]

    [%%template:
    [@@@kind.default k = (s_kinds, value_or_null mod external64)]

    (** [unsafe_swap_modify a b] swaps the values at [a] and [b]. A no-op if ['a : void].

        [unsafe_swap_modify] is to {!unsafe_swap} as {!unsafe_modify} is to {!unsafe_set}. *)
    val unsafe_swap_modify : ('a : k). 'a t -> 'a t -> unit
    [@@zero_alloc]]
  end

  (** Versions of all the signatures with the [i] type specialized to either [isize] or
      [i64] *)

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

    module type External = sig
      include External_i [@mode v] with type i := I.t (** @inline *)
    end

    module type Generic = sig
      include Generic_i [@mode v] with type i := I.t (** @inline *)
    end]
  end
end

module type Ptr = sig @@ portable
  (** ['a Ptr.Imm.t] and ['a Ptr.t] respectively represent immutable and mutable pointers
      to unboxed ['a]s, in either managed or external memory. In particular, they support
      interior pointers, i.e. pointers to some type contained within a larger block, such
      as a record field or array element. But they are also suitable for representing
      pointers to off-heap memory, such as that which backs a [Bigstring.t].

      This module exposes a number of operations such as [reinterpret_type] and [advance]
      which are themselves considered safe. However, reading or writing through the
      resulting pointer is fundamentally unsafe. For safe pointer-like types, see the
      {!Addr} interface. For safe possibly-empty contiguous-in-memory sequences, see the
      {!Slice} interface.

      We use the modes [read_write], [read], and [immutable] to track what visibility a
      pointer has to some memory. Because modes are deep, values read out of of a
      ['a Ptr.Imm.t] or ['a Ptr.t] must have the same visibility as the pointer itself.
      Furthermore, one must have [read_write] visibility to a [Ptr.t] to write through it.
      This interface currently does not support ['a Ptr.t @ immutable], because one could
      neither read nor write through it.

      We use the [global] and [local] modes to track the locality of a pointer, allowing
      us to refer to stack-allocated objects.

      It is always safe to convert an ['a Ptr.Imm.t] to an ['a Ptr.t @ read], since this
      "forgets" that the backing memory is immutable, but does not itself permit mutation.
      This can be accomplished via the [of_imm] function below. In general, library
      authors dealing with read-only pointers should prefer to produce ['a Ptr.Imm.t]s in
      covariant positions (when possible) and accept ['a Ptr.t @ read]s in contravariant
      positions. Be careful demanding an ['a Ptr.Imm.t] as an argument to your API, unless
      you absolutely need to know that _no one_ may mutate the memory!

      For example, one might implement functions to obtain pointers to particular elements
      of [array]s or [iarray]s:
      {[
        let ptr_at (type a : immediate) (arr : a array) i : a Ptr.t =
          let ptr : a Ptr.t = Ptr.reinterpret_value arr in
          (Ptr.advance [@kind immediate]) ptr ~by:i
        ;;

        let imm_ptr_at (type a : immediate) (arr : a iarray) i : a Ptr.Imm.t =
          let ptr : a Ptr.Imm.t = Ptr.Imm.reinterpret_value arr in
          (Ptr.advance [@kind immediate]) ptr ~by:i
        ;;
      ]}

      Then, one might implement functions to read or write through such pointers:
      {[
        let read_ptr (type a : immediate) (ptr : a Ptr.t @ read) : a = Ptr.unsafe_get ptr

        let write_ptr (type a : immediate) (ptr : a Ptr.t @ read_write) (x : a) =
          Ptr.unsafe_set ptr x
        ;;
      ]}

      Finally, one could use [read_ptr] with both [array] and [iarray] pointers, but
      [write_ptr] could only be used for [array] pointers:
      {[
        let array_unsafe_get arr i = read_ptr (ptr_at arr i)
        let iarray_unsafe_get arr i = read_ptr (Ptr.of_imm (imm_ptr_at arr i))
        let array_unsafe_set arr i x = write_ptr (ptr_at arr i) x
      ]} *)

  open Definitions

  (** Many operations in the [Ptr] interfaces circumvent the type system. Those that do so
      most flagrantly have names that begin with [magic_] or [reinterpret_].
      - [magic_] signifies that the function disregards the type of some non-[ptr] OCaml
        value. For example, [magic_with_bigarray1] forgets the type of the bigarray's
        contents.
      - [reinterpret_] signifies that the function disregards the pointee type of a [ptr].
        For example, [reinterpret_type] allows changing the pointee type of an ['a ptr] to
        any type with the same kind as ['a].

      We previously thought to name [reinterpret_value] [magic_of_value] instead. We opted
      for [reinterpret_] because its behavior is most similar to [reinterpret_type] and
      [reinterpret_kind] --- its argument is a pointer (in the form of an OCaml block),
      and it returns a [ptr] with arbitrary pointee at no runtime cost. *)

  (** @inline *)
  include module type of struct
    include With_i (I64) (** @inline *)
  end

  module type Mut = sig
    include Mut (** @inline *)
  end

  module Ext : sig
    include Ext_i with type i := int64_u (** @inline *)
  end

  (** @inline *)
  include
    Ptr_i
    with type ('a : any) ext := 'a Ext.t
     and type (+'a : any) Imm.ext := 'a Ext.Imm.t
     and type i := int64_u

  module Isize : sig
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
         and type i := nativeint_u
    end

    (** @inline *)
    include
      Ptr_i
      with type ('a : any) t = 'a t
       and type (+'a : any) Imm.t = 'a Imm.t
       and type ('a : any) ext := 'a Ext.t
       and type (+'a : any) Imm.ext := 'a Ext.Imm.t
       and type i := nativeint_u
  end
end]
