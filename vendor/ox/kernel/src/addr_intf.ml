open! Base
open Unboxed_datatypes

[%%template
[@@@kind_set.define
  s_kinds_non_value
  = ( base_non_value
    , bits8
    , bits16
    , void
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

(* This set should remain in sync with [s_kinds] in [ptr_intf.ml]. *)
[@@@kind_set.define s_kinds = (s_kinds_non_value, value_or_null, word & value_or_null)]

module Definitions = struct
  [%%template
  [@@@mode.default (v, v') = ((read_write, read), (immutable, write))]

  module type [@kind ptr_kind = (value_or_null & bits64, bits64)] S = sig @@ portable
    type ('a : value_or_null, 'b : any) idx : bits64
    type ('a : any) ptr : ptr_kind
    type ('a : any) t : ptr_kind
    type ('a : k) t = 'a t [@@kind k = s_kinds_non_value]

    [%%template:
    [@@@mode.default v = (read_write, read, write, v)]

    (** Interpret an unsafe pointer as a safe reference. *)
    external unsafe_of_ptr
      : ('a : any).
      ('a ptr[@local_opt]) @ v -> ('a t[@local_opt]) @ v
      = "%identity"

    (** Interpret a safe reference as an unsafe pointer. *)
    external to_ptr
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a ptr[@local_opt]) @ v
      = "%identity"

    [@@@mode.default l = (global, local)]

    (** Deepen an ['a] reference to an interior ['b] reference. For example, given mutable
        or immutable arrays of some unboxed record type:
        {[
          type r =
            #{ foo : i64
             ; bar : i64
             }
        ]}

        One can obtain a reference to one element of an array, then deepen it to some
        field of the record:
        {[
          let nth_foo (arr : r array) n : i64 Addr.t =
            let nth_r : r Addr.t = Slice.addr_at (Slice.of_array arr) n in
            Addr.deepen nth_r ~f:(fun r -> (.idx_mut(r).#foo))
          ;;

          let nth_bar (arr : r iarray) n : i64 Addr.Imm.t =
            let nth_r : r Addr.Imm.t = Slice.Imm.addr_at (Slice.Imm.of_iarray arr) n in
            Addr.Imm.deepen nth_r ~f:(fun r -> (.idx_imm(r).#bar))
          ;;
        ]} *)
    val deepen
      : ('a : any) ('b : any).
      'a t @ l v
      -> f:(('c : value_or_null). ('c, 'a) idx -> ('c, 'b) idx) @ local once
      -> 'b t @ l v]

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
    [@@@kind.default k = s_kinds]
    [@@@mode.default v = (read_write, read)]
    [@@@alloc.default a @ l = (heap @ global, stack @ local)]

    val sexp_of_t : ('a : k). ('a @ l v -> Sexp.t @ l) -> 'a t @ l v -> Sexp.t @ l]
  end

  module type Generic = sig @@ portable
    include S [@kind value_or_null & bits64] [@mode v]

    type ('a : any) ext : bits64

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

    (** Construct a reference to any value with a [void] layout. *)
    val of_void : ('a : void). 'a @ l v -> 'a t @ l v
    [@@zero_alloc]

    (** Convert an external reference to a generic reference. *)
    val of_ext : ('a : any). 'a ext @ l v -> 'a t @ l v
    [@@zero_alloc]

    (** Convert an ['a t] into an ['a Ext.t] if it is trivial to do so.

        For ['a t]s created via {!of_ext} (or by {!deepen}ing such a reference),
        [to_ext t] returns [Some t'] such that [of_ext t' === t].

        For other references, [to_ext t] returns [None].

        N.B.:
        - It is possible to hold a [t] that points to external (not GC-managed) memory for
          which [to_ext t] is [None] (for example, if [t] was created by calling [of_idx]
          on an OCaml value that was [malloc]ed from C).
        - It is possible to hold a [t] that points to internal (GC-managed) memory for
          which [to_ext t] is [Some _] (for example, if [t] was created from a
          stack-allocated OCaml value by means of
          [Ox.Mem.Expert.of_ocaml_block_that_never_moves]).
        - [to_ext (of_void x)] is [Some _], since references to [void]s do not point into
          the OCaml heap *)
    val to_ext
      : ('a : any).
      Native_witness_kernel.t -> 'a t @ l v -> ('a ext Option_u.t[@kind bits64]) @ l v

    (** Create a reference from an OCaml block and an index within said block. *)
    val of_idx
      : ('a : value) ('b : any) ('c : any).
      'a @ l v -> ('a, 'c) idx -> 'c t @ l v
    [@@zero_alloc]]
  end

  module type External = sig @@ portable
    include S [@kind bits64] [@mode v]

    (** [equal_address a b] is true iff [a] and [b] refer to the same address. *)
    val equal_address
      : ('a : any) ('b : any).
      'a t @ immutable local -> 'b t @ immutable local -> bool
    [@@zero_alloc]

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

    (** Construct a reference to any value with a [void] layout. *)
    val of_void : ('a : void). Native_witness_kernel.t -> 'a @ l v -> 'a t @ l v
    [@@zero_alloc]]
  end]

  module type Mut = sig @@ portable
    type ('a : any) imm : any
    type ('a : any) t : any

    [%%template:
    [@@@kind.default k = s_kinds]

    (** [swap a b] swaps the values at [a] and [b]. A no-op if ['a : void]. *)
    val swap : ('a : k mod external64). 'a t -> 'a t -> unit
    [@@zero_alloc]]

    [%%template:
    [@@@mode.default l = (global, local)]

    (** Convert an immutable reference to a mutable reference with read-only visibility. *)
    val of_imm : ('a : any). 'a imm @ l read -> 'a t @ l read
    [@@zero_alloc]]
  end
end

module type Addr = sig @@ portable
  (** ['a Addr.Imm.t] and ['a Addr.t] respectively represent immutable and mutable
      references to unboxed ['a]s, in either managed or external memory. In particular,
      they support interior references, i.e. references to some type contained within a
      larger block, such as a record field or array element. But they are also suitable
      for representing references to off-heap memory, such as that which backs a
      [Bigstring.t].

      Any reference obtained via safe operations is guaranteed safe to read or write. For
      unsafe reference-like types, see the {!Ptr} interface. For safe possibly-empty
      contiguous-in-memory sequences, see the {!Slice} interface.

      We use the modes [read_write], [read], and [immutable] to track what visibility a
      reference has to some memory. Because modes are deep, values read out of a
      ['a Addr.Imm.t] or ['a Addr.t] must have the same visibility as the reference
      itself. Furthermore, one must have [read_write] visibility to a [Addr.t] to write
      through it. This interface currently does not support ['a Addr.t @ immutable],
      because one could neither read nor write through it.

      We use the [global] and [local] modes to track the locality of a reference, allowing
      us to refer to stack-allocated objects.

      It is always safe to convert an ['a Addr.Imm.t] to an ['a Addr.t @ read], since this
      "forgets" that the backing memory is immutable, but does not itself permit mutation.
      This can be accomplished via the [of_imm] function below. In general, library
      authors dealing with read-only references should prefer to produce ['a Addr.Imm.t]s
      in covariant positions (when possible) and accept ['a Addr.t @ read]s in
      contravariant positions. Be careful demanding an ['a Addr.Imm.t] as an argument to
      your API, unless you absolutely need to know that _no one_ may mutate the memory!

      For example, one might use {!Slice} functions to obtain references to particular
      elements of [array]s or [iarray]s:
      {[
        let addr_at (type a : immediate) (arr : a array) i : a Addr.t =
          Slice.addr_at (Slice.of_array arr) i
        ;;

        let imm_addr_at (type a : immediate) (arr : a iarray) i : a Addr.Imm.t =
          Slice.Imm.addr_at (Slice.Imm.of_iarray arr) i
        ;;
      ]}

      Then, one might implement functions to read or write through such references:
      {[
        let read_addr (type a : immediate) (ptr : a Addr.t @ read) : a = Addr.get ptr

        let write_addr (type a : immediate) (ptr : a Addr.t @ read_write) (x : a) =
          Addr.set ptr x
        ;;
      ]}

      Finally, one could use [read_addr] with both [array] and [iarray] references, but
      [write_addr] could only be used for [array] references:
      {[
        let array_safe_get arr i = read_addr (addr_at arr i)
        let iarray_safe_get arr i = read_addr (Addr.of_imm (imm_addr_at arr i))
        let array_safe_set arr i x = write_addr (addr_at arr i) x
      ]} *)

  (** @inline *)
  include module type of struct
    include Definitions (** @inline *)
  end

  module Ext : sig
    (** Reference to a mutable unboxed ['a], guaranteed to be in external memory. *)
    type ('a : any) t : bits64 mod many stateless unyielding with 'a =
      private
      'a Ptr.Ext.t

    (** @inline *)
    include
      External
      [@mode read_write]
      with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
       and type ('a : any) ptr := 'a Ptr.Ext.t
       and type ('a : any) t := 'a t

    module Imm : sig
      (** Reference to an immutable unboxed ['a], guaranteed to be in external memory.

          The memory itself is impossible to mutate, except by [unique] overwriting at
          some point in the future. *)
      type (+'a : any) t : bits64 mod immutable many stateless unyielding with 'a =
        private
        'a Ptr.Ext.Imm.t

      (** @inline *)
      include
        External
        [@mode immutable]
        with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t
         and type ('a : any) ptr := 'a Ptr.Ext.Imm.t
         and type ('a : any) t := 'a t

      [%%template:
      [@@@mode.default v = (read_write, read, write, immutable)]

      (** [get t] reads the value at the address referenced by [t]. *)
      external get
        : ('a : any).
        ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
        = "%unsafe_get_ext_ptr_imm"
      [@@layout_poly]]
    end

    (** @inline *)
    include Mut with type ('a : any) imm := 'a Imm.t and type ('a : any) t := 'a t

    [%%template:
    [@@@mode.default v = (read_write, read)]

    (** [get t] reads the value at the address referenced by [t]. *)
    external get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      = "%unsafe_get_ext_ptr"
    [@@layout_poly]]

    (** [set t x] writes [x] to the address referenced by [t]. *)
    external set
      : ('a : any mod external64).
      ('a t[@local_opt]) @ write -> 'a -> unit
      = "%unsafe_set_ext_ptr"
    [@@layout_poly]
  end

  (** Reference to a mutable unboxed ['a], in either managed or external memory. *)
  type ('a : any) t : (value_or_null & bits64) mod many stateless unyielding with 'a =
    private
    'a Ptr.t

  (** @inline *)
  include
    Generic
    [@mode read_write]
    with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
     and type ('a : any) ptr := 'a Ptr.t
     and type ('a : any) ext := 'a Ext.t
     and type ('a : any) t := 'a t

  [%%template:
  [@@@mode.default v = (read_write, read)]

  (** [get t] reads the value at the address referenced by [t]. *)
  external get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    = "%unsafe_get_ptr"
  [@@layout_poly]]

  module Imm : sig
    (** Reference to an immutable unboxed ['a], in either managed or external memory.

        The memory itself is impossible to mutate, except by [unique] overwriting at some
        point in the future. *)
    type (+'a : any)
         t :
         (value_or_null & bits64) mod immutable many stateless unyielding with 'a =
      private
      'a Ptr.Imm.t

    (** @inline *)
    include
      Generic
      [@mode immutable]
      with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.Imm.t
       and type ('a : any) ptr := 'a Ptr.Imm.t
       and type ('a : any) ext := 'a Ext.Imm.t
       and type ('a : any) t := 'a t

    [%%template:
    [@@@mode.default v = (read_write, read, write, immutable)]

    (** [get t] reads the value at the address referenced by [t]. *)
    external get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      = "%unsafe_get_ptr_imm"
    [@@layout_poly]]
  end

  (** @inline *)
  include Mut with type ('a : any) imm := 'a Imm.t and type ('a : any) t := 'a t

  [%%template:
  [@@@mode.default l = (global, local)]

  (** [of_idx_imm obj idx] is shorthand for [of_imm (Imm.of_idx obj idx)]. *)
  val of_idx_imm : ('a : value) ('b : any). 'a @ l -> ('a, 'b) idx_imm -> 'b t @ l read
  [@@zero_alloc]]

  (** [set t x] writes [x] to the address referenced by [t]. *)
  external set
    : ('a : any mod external64).
    ('a t[@local_opt]) @ write -> 'a -> unit
    = "%unsafe_set_ptr"
  [@@layout_poly]

  [%%template:
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  (** [of_ref r] produces a mutable reference to [r.contents]. *)
  val of_ref : ('a : value_or_null). 'a ref @ l v -> 'a t @ l v
  [@@zero_alloc]]

  (** [modify t x] writes [x] to the address referenced by [t]. May incur [caml_modify]
      (or [caml_modify_local]) if ['a : value_or_null].

      Unlike [set], which can only be used with types that cross externality, [modify] can
      be used with internal types. However, the external restriction on [set] guarantees
      that calls to [set] never incur a [caml_modify]. *)
  external modify
    : ('a : any).
    ('a t[@local_opt]) @ write -> 'a -> unit
    = "%unsafe_set_ptr"
  [@@layout_poly]

  [%%template:
  [@@@kind.default k = (s_kinds, value_or_null mod external64)]

  (** [swap_modify a b] swaps the values at [a] and [b]. A no-op if ['a : void].

      [swap_modify] is to {!swap} as {!modify} is to {!set}. *)
  val swap_modify : ('a : k). 'a t -> 'a t -> unit
  [@@zero_alloc]]
end]
