open! Base
open Ox_reexport

module Definitions = struct
  module type Mem_i = sig @@ portable
    (** The [Mem] interface --- unlike [Ptr] and [Addr] --- does not provide memory safety
        guarantees, in the sense that the interface does not guarantee that programs that
        only invoke functions without the [unsafe_] prefix are memory safe. It is always
        the caller's responsibility to ensure that operations that access the memory
        backing a [Mem.t] are safe.

        Some functions are additionally prefixed [magic_] to indicate that they violate
        type-safety.

        Some functions are additionally prefixed [unsafe_] to indicate that their use
        involves an unsafety or subtlety beyond the usual assumptions for [Mem]; this is
        not meant to indicate that the remaining functions are "safe." *)

    (** An untyped pointer to a region of external memory of unknown length. *)
    type t : bits64 mod external_ many stateless unyielding

    type i : any

    (** Create a [Mem.t] from an arbitrary address. *)
    val create : i -> t [@@zero_alloc]

    (** The null pointer. Represents the address [0x0]. *)
    val null : t

    (** [is_null t] is true iff [t] represents the same address as [null]. *)
    val is_null : t @ immutable local -> bool
    [@@zero_alloc]

    (** [is_aligned t ~alignment] is true iff [t]'s address is a multiple of [alignment].
        [alignment] must be a power of two. *)
    val is_aligned : t @ immutable local -> alignment:i -> bool
    [@@zero_alloc]

    (** [to_raw_address t] returns the address represented by [t]. It is the inverse of
        {!create}.

        NOTE WELL: [to_raw_address] can be used to bypass checks of safety properties
        embedded in the mode system. For example, it is possible to reimplement
        [unsafe_globalize] by writing [Mem.create (Mem.to_raw_address t)].

        If you find yourself reaching for [to_raw_address], it is probably a sign that
        there's something missing from the [Mem] interface, and you should speak with the
        [Ox] reviewers. *)
    val to_raw_address : t @ immutable local -> i
    [@@zero_alloc]

    (** [compare_address t1 t2] compares the addresses represented by [t1] and [t2].

        We return an [i64] because the code gen is worse for any other integer width we
        could return. *)
    val compare_address : t @ immutable local -> t @ immutable local -> I64.t
    [@@zero_alloc]

    (** The module [Compare_address] contains comparisons over the addresses represented
        by two [mem]s. These comparisons often have better codegen than performing [I64]
        comparisons on the result of [compare_address]. *)
    module Compare_address : sig
      external ( = )
        :  t @ immutable local
        -> t @ immutable local
        -> bool
        = "%int64#_equal"

      external ( <> )
        :  t @ immutable local
        -> t @ immutable local
        -> bool
        = "%int64#_notequal"

      external ( < )
        :  t @ immutable local
        -> t @ immutable local
        -> bool
        = "%int64#_lessthan"

      external ( > )
        :  t @ immutable local
        -> t @ immutable local
        -> bool
        = "%int64#_greaterthan"

      external ( <= )
        :  t @ immutable local
        -> t @ immutable local
        -> bool
        = "%int64#_lessequal"

      external ( >= )
        :  t @ immutable local
        -> t @ immutable local
        -> bool
        = "%int64#_greaterequal"
    end

    [%%template:
    [@@@mode.default v = (read_write, read, write)]

    (** Create from a pointer of arbitrary type. *)
    external of_ptr
      : ('a : any).
      ('a Ptr.Ext.t[@local_opt]) @ v -> (t[@local_opt]) @ v
      = "%identity"

    (** Interpret as a pointer of arbitrary type. *)
    external to_ptr
      : ('a : any).
      (t[@local_opt]) @ v -> ('a Ptr.Ext.t[@local_opt]) @ v
      = "%identity"]

    (** [sub t1 t2] returns the byte difference [t1 - t2]. The result is only meaningful
        when both pointers are into the same contiguous allocation. *)
    val sub : t @ immutable local -> t @ immutable local -> i

    [%%template:
    [@@@mode.default v = (read_write, read)]

    (** [magic_get t] reads a value of arbitrary type from the location pointed to by [t]. *)
    external magic_get
      : ('a : any).
      (t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      = "%unsafe_get_ext_ptr"
    [@@layout_poly]]

    (** [magic_set t] writes a value of arbitrary type to the location pointed to by [t]. *)
    external magic_set
      : ('a : any mod external64).
      t @ local write -> 'a -> unit
      = "%unsafe_set_ext_ptr"
    [@@layout_poly]

    [%%template:
    [@@@kind.default k = (base_or_null, bits8, bits16, void)]

    [@@@mode.default
      v = (read_write, read, write), o = (many, once), u = (aliased, unique)]

    (** [with_bigstring b ~f] calls [f] with an untyped pointer to [b]'s backing memory,
        while ensuring that [b] is kept alive for the duration of [f]. *)
    val with_bigstring
      : ('a : k).
      Base_bigstring.t @ local v -> f:(t @ local v -> 'a @ o u) @ local once -> 'a @ o u]

    [%%template:
    [@@@mode.default v = (read_write, read, write)]

    (** [unsafe_globalize] allows a [Mem.t] to escape its region. This is especially
        unsafe because it may allow a [Mem.t] to survive longer than the object it was
        created from, after which operations on the [Mem.t] that would have been safe in
        the pointee-object's lifetime become unsafe. *)
    val unsafe_globalize : t @ local v -> t @ v
    [@@zero_alloc]]

    (** [copy_nonoverlapping ~src ~dst ~len] copies [len] bytes from [src] to [dst]. The
        ranges [\[src, src + len)] and [\[dst, dst + len)] must not overlap. If they do
        overlap, the behavior is undefined.

        Implemented via [memcpy] *)
    val copy_nonoverlapping : src:t @ local read -> dst:t @ local write -> len:i -> unit
    [@@zero_alloc]

    (** [copy ~src ~dst ~len] copies [len] bytes from [src] to [dst].

        Implemented via [memmove] *)
    val copy : src:t @ local read -> dst:t @ local write -> len:i -> unit
    [@@zero_alloc]

    (** [compare_bytes t1 t2 ~len] compares [len] bytes in [t1] with [len] bytes in [t2].
        Returns a negative integer if the first region is less than the second, zero if
        they are equal, or a positive integer if the first region is greater.

        Implemented via [memcmp] *)
    val compare_bytes : t @ local read -> t @ local read -> len:i -> I32.t
    [@@zero_alloc]

    (** [fill t ~len byte] writes [byte] to [len] bytes in [t].

        Implemented via [memset] *)
    val fill : t @ local write -> len:i -> U8.t -> unit
    [@@zero_alloc]

    (** [copy_from_string ~src ~dst ~len] copies the first [len] bytes of the string [src]
        to [dst].

        [copy_from_string] does no bounds checks.

        [copy_from_string] is implemented via [copy_nonoverlapping] and therefore may not
        be used when [src] and [dst] overlap. *)
    val copy_from_string : src:string @ local -> dst:t @ local write -> len:i -> unit
    [@@zero_alloc]

    (** [copy_to_bytes ~src ~dst ~len] copies [len] bytes from [src] to the bytes [dst].

        [copy_to_bytes] does no bounds checks.

        [copy_to_bytes] is implemented via [copy_nonoverlapping] and therefore may not be
        used when [src] and [dst] overlap. *)
    val copy_to_bytes : src:t @ local read -> dst:bytes @ local write -> len:i -> unit
    [@@zero_alloc]

    (** [get_bytes t ~len] reads [len] bytes and returns them as a [bytes].

        [get_bytes] performs no bounds checks. This includes the [len >= 0] and
        [len <= Sys.max_string_length] that [Bytes.create] would typically check. *)
    val%template get_bytes : t @ local read -> len:i -> bytes @ l unique
    [@@alloc a @ l = (heap_global, stack_local)] [@@zero_alloc_if_stack a]

    (** [get_string t ~len] reads [len] bytes and returns them as a [string].

        [get_string] performs no bounds checks. This includes the [len >= 0] and
        [len <= Sys.max_string_length] that [String.make] would typically check. *)
    val%template get_string : t @ local read -> len:i -> string @ l unique
    [@@alloc a @ l = (heap_global, stack_local)] [@@zero_alloc_if_stack a]

    (** [get_head_padded_fixed_string ~padding t ~len] reads [len] bytes and returns them
        as a string with leading [padding] characters stripped. *)
    val%template get_head_padded_fixed_string
      :  padding:U8.t
      -> t @ local read
      -> len:i
      -> string @ l unique
    [@@alloc a @ l = (heap_global, stack_local)] [@@zero_alloc_if_stack a]

    (** [set_head_padded_fixed_string ~padding t ~len ~src ~src_len] writes the first
        [src_len] bytes of [src] right-aligned into a [len]-byte field, filling leading
        bytes with [padding].

        [set_head_padded_fixed_string] performs no bounds checks.

        [set_head_padded_fixed_string] is implemented via [copy_nonoverlapping] and
        therefore may not be used when [src] and [t] overlap.

        Even though we only expect that clients will call this function with
        [src_len = String.length src], we allow passing [src_len] to avoid the expensive
        [String.length] calculation in cases where the length is already known to the
        client. *)
    val set_head_padded_fixed_string
      :  padding:U8.t
      -> t @ local write
      -> len:i
      -> src:string @ local
      -> src_len:i
      -> unit
    [@@zero_alloc]

    (** [get_tail_padded_fixed_string ~padding t ~len] reads [len] bytes and returns them
        as a string with trailing [padding] characters stripped. *)
    val%template get_tail_padded_fixed_string
      :  padding:U8.t
      -> t @ local read
      -> len:i
      -> string @ l unique
    [@@alloc a @ l = (heap_global, stack_local)] [@@zero_alloc_if_stack a]

    (** [set_tail_padded_fixed_string ~padding t ~len ~src ~src_len] writes the first
        [src_len] bytes of [src] left-aligned into a [len]-byte field, filling trailing
        bytes with [padding].

        [set_tail_padded_fixed_string] performs no bounds checks.

        [set_tail_padded_fixed_string] is implemented via [copy_nonoverlapping] and
        therefore may not be used when [src] and [t] overlap.

        Even though we only expect that clients will call this function with
        [src_len = String.length src], we allow passing [src_len] to avoid the expensive
        [String.length] calculation in cases where the length is already known to the
        client. *)
    val set_tail_padded_fixed_string
      :  padding:U8.t
      -> t @ local write
      -> len:i
      -> src:string @ local
      -> src_len:i
      -> unit
    [@@zero_alloc]

    val get_i8 : t @ local read -> I8.t [@@zero_alloc]
    val get_u8 : t @ local read -> U8.t [@@zero_alloc]
    val set_i8 : t @ local write -> I8.t -> unit [@@zero_alloc]
    val set_u8 : t @ local write -> U8.t -> unit [@@zero_alloc]
    val get_i16 : t @ local read -> I16.t [@@zero_alloc]
    val get_u16 : t @ local read -> U16.t [@@zero_alloc]
    val set_i16 : t @ local write -> I16.t -> unit [@@zero_alloc]
    val set_u16 : t @ local write -> U16.t -> unit [@@zero_alloc]
    val get_i32 : t @ local read -> I32.t [@@zero_alloc]
    val get_u32 : t @ local read -> U32.t [@@zero_alloc]
    val set_i32 : t @ local write -> I32.t -> unit [@@zero_alloc]
    val set_u32 : t @ local write -> U32.t -> unit [@@zero_alloc]
    val get_i64 : t @ local read -> I64.t [@@zero_alloc]
    val get_u64 : t @ local read -> U64.t [@@zero_alloc]
    val set_i64 : t @ local write -> I64.t -> unit [@@zero_alloc]
    val set_u64 : t @ local write -> U64.t -> unit [@@zero_alloc]

    (** These [val]s are just to assist discoverability of the names that bind established
        [string.h] functions. *)

    val memcmp : [ `use_compare_bytes ]
    [@@alert
      renamed_cstring_functions "use [compare_bytes] to call [memcmp] from [string.h]"]

    val memcpy : [ `use_copy_nonoverlapping ]
    [@@alert
      renamed_cstring_functions
        "use [copy_nonoverlapping] to call [memcpy] from [string.h]"]

    val memmove : [ `use_copy ]
    [@@alert renamed_cstring_functions "use [copy] to call [memmove] from [string.h]"]

    val memset : [ `use_fill ]
    [@@alert renamed_cstring_functions "use [fill] to call [memset] from [string.h]"]

    module As_bigstring : sig
      (** [Mem.As_bigstring.t] provides utilities for creating and manipulating bigstring
          views into a [mem] *)

      type mem := t

      (** A bigstring whose backing memory is not managed by OCaml. This means it is
          (relatively speaking) safe to re-use the same [t] with different user-supplied
          data pointers *)
      type t = private Base_bigstring.t

      (** [create mem ~len] allocates an OCaml bigstring whose backing memory is at [mem]. *)
      val create : mem -> len:i -> t

      (** Like [create], but produces a [local] bigstring from a [local] [mem] *)
      val create_local : mem @ local -> len:i -> t @ local

      (** Index to the data ptr field of the bigstring. Use caution when setting this
          field for some [t], as doing so also changes the backing memory of
          [Bigstring.t]s exposed from [t], and normal OCaml code can assume that that
          bigstring remains valid. *)
      val data : (t, mem) Idx.t

      (** Index to the length field of the bigstring. Use caution when setting this field
          for some [t], as doing so also changes the backing memory of [Bigstring.t]s
          exposed from [t], and normal OCaml code can assume that that bigstring remains
          valid. *)
      val length : (t, i) Idx.t
    end

    (** Allocates a block of uninitialized memory of given length from the stack. *)
    val alloc_stack : len:i -> t @ local unique

    module Expert : sig
      [%%template:
      [@@@mode.default u = (aliased, unique), v = (read_write, read, write, immutable)]

      (** Reinterpret [t] as an OCaml value. The memory at [t] must have the bit
          representation of a valid OCaml block. In particular, this means that the word
          before [t] must be a valid OCaml header.

          [to_ocaml_value_must_be_valid_block] is especially dangerous if misused. If you
          believe you're in a position where you can't get the codegen you need using
          other functions in this file, reach out to an [ox] reviewer to review your
          callsite. *)
      external to_ocaml_value_must_be_valid_block
        : ('a : value_or_null).
        (t[@local_opt]) @ u v -> ('a[@local_opt]) @ u v
        @@ portable
        = "caml_no_bytecode_impl" "caml_native_pointer_to_value"
      [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

      (** Returns a pointer to the start of an ocaml value.

          This is like [Ptr.reinterpret_value], except:
          - [Ptr.reinterpret_value obj] returns a pointer that keeps [obj] alive and
            follows it when it's moved by the GC.
          - [Mem.of_ocaml_block_that_never_moves obj] is just the corresponding raw
            pointer, and will be left behind if the GC moves or deallocates [obj].

          Calling [of_ocaml_block_that_never_moves] on an immediate (such as an [int])
          will treat the immediate as a pointer, which is almost certainly incorrect, as
          OCaml immediates end in a 1.

          Currently, the only ways to ensure that it is safe to use this function are:
          - Supply an argument that you know is stack-allocated, and that is being kept
            alive until the end of the region (e.g. by a [Sys.opaque_identity]; see
            example [1]). Note: knowing that a value is [@ local] does _not_ tell you that
            it is stack allocated. If you want to check dynamically at runtime, use
            [Obj.stack_or_heap] (though note that it is slow).
          - Supply an argument that you know is externally allocated (e.g. via
            [lib/ext_allocator]) and will not be [free]d until you are done with the
            resulting [Mem.t]

          [1] Example use with a stack-allocated value:

          After your last use of the [Mem.t], use the original object (e.g. with
          [Sys.opaque_identity]). This is important because if you do:

          {[
            let bytes = Bytes.create_local 8 in
            let ptr = Mem.of_ocaml_block_that_never_moves bytes in
            let x = Mem.get_i64 ptr in
          ]}

          Then the compiler is free to shrink the local stack to free [bytes] between
          lines 2 and 3 because [bytes] is no longer in use past that point. In this case,
          you can make this safe by calling [Sys.opaque_identity] after the final use of
          the derived [Mem.t]:

          {[
            let bytes = Bytes.create_local 8 in
            let ptr = Mem.of_ocaml_block_that_never_moves bytes in
            let x = Mem.get_i64 ptr in
            ignore (Sys.opaque_identity bytes : bytes)
          ]} *)

      external of_ocaml_block_that_never_moves
        : ('a : value_or_null).
        'a @ local u v -> t @ local u v
        @@ portable
        = "caml_no_bytecode_impl" "caml_native_pointer_of_value"
      [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]]
    end
  end
end

module type Mem = sig @@ portable
  open Definitions

  include Mem_i with type i := I64.t (** @inline *)

  (*_ We pull [add] out from the shared [Mem_i] interface so that we can expose it as a
      [[@local_opt]] external in the [i64] case. *)

  [%%template:
  [@@@mode.default v = (read_write, read, write)]

  (** [add t b] adds [b] bytes to [t]. *)
  external add : (t[@local_opt]) @ v -> I64.t -> (t[@local_opt]) @ v = "%int64#_add"]

  module Isize : sig
    (** @inline *)
    include Mem_i with type t = t and type i := Isize.t

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    (** [add t b] adds [b] bytes to [t]. *)
    val add : t @ l v -> Isize.t -> t @ l v
    [@@zero_alloc]]
  end
end
