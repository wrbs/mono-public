open! Base
open Ox_reexport

[%%template
[@@@kind_set.define s_kinds = (base_or_null, bits8, bits16, void, bits64 & bits64)]

module Definitions = struct
  module type Buf_i = sig @@ portable
    (** The [Buf] interface --- unlike [Slice] --- does not provide memory safety
        guarantees, in the sense that the interface does not guarantee that programs that
        only invoke functions without the [unsafe_] prefix are memory safe. It is always
        the caller's responsibility to ensure that operations that access the memory
        backing a [Buf.t] are safe.

        Some functions are additionally prefixed [magic_] to indicate that they violate
        type-safety.

        Some functions are additionally prefixed [unsafe_] to indicate that their use
        involves an unsafety or subtlety beyond the usual assumptions for [Buf]; this is
        not meant to indicate that the remaining functions are "safe." *)

    (** An untyped buffer of a region of external memory of known length. *)
    type t = private
      #{ mem : Mem.t
       ; len : Isize.t
       }

    type i : any

    (** [length t] is the number of contiguous bytes contained in [t]. *)
    val length : t @ immutable local -> i
    [@@zero_alloc]

    (** [mem t] is the [Mem.t] pointing to the beginning of [t] *)
    val mem : t @ l v -> Mem.t @ l v
    [@@mode l = (global, local), v = (read, write, read_write)] [@@zero_alloc]

    (** Allocates a block of uninitialized memory of given length from the stack. *)
    val alloc_stack : len:i -> t @ local unique

    [%%template:
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    (** Forget the type of a slice. *)
    val magic_of_slice : ('a : k). 'a Slice.Ext.t @ l v -> t @ l v
    [@@kind k = s_kinds] [@@zero_alloc]

    (** Reinterpret as a slice of arbitrary type.

        [magic_to_slice { mem; len }] raises if [len] is not a multiple of
        [Ptr.Ext.array_element_size_in_bytes mem]. *)
    val magic_to_slice : ('a : k). t @ l v -> 'a Slice.Ext.t @ l v
    [@@kind k = s_kinds] [@@zero_alloc]

    (** Reinterpret as a slice of arbitrary sized type without checking that the
        [length buf] is divisible by the size of ['a]. *)
    val magic_to_slice_trunc : ('a : k). t @ l v -> 'a Slice.Ext.t @ l v
    [@@kind k = s_kinds] [@@zero_alloc]

    (** Reinterpret a byte slice. *)
    val of_slice : U8.t Slice.Ext.t @ l v -> t @ l v
    [@@zero_alloc]

    (** Reinterpret as a byte slice. *)
    val to_slice : t @ l v -> U8.t Slice.Ext.t @ l v
    [@@zero_alloc]

    (** [unsafe_create mem ~len] creates a buffer of [len] bytes, starting at [mem]. *)
    val unsafe_create : Mem.t @ l v -> len:i -> t @ l v
    [@@zero_alloc]]

    [%%template:
    [@@@alloc.default a @ l = (heap_global, stack_local)]

    (** Allocate a fresh [bytes] containing a copy of [t]. *)
    val to_bytes : t @ local read -> bytes @ l unique
    [@@zero_alloc_if_stack a]

    (** Allocate a fresh [string] containing a copy of [t]. *)
    val to_string : t @ local read -> string @ l unique
    [@@zero_alloc_if_stack a]]

    [%%template:
    [@@@mode.default v = (read_write, read, write)]

    (** [unsafe_globalize] allows a [Buf.t] to escape its region. This is especially
        unsafe because it may allow a [Buf.t] to survive longer than the object it was
        created from, after which operations on the [Buf.t] that would have been safe in
        the pointee-object's lifetime become unsafe. *)
    val unsafe_globalize : t @ local v -> t @ v
    [@@zero_alloc]]

    module type Operations := sig
      [%%template:
      [@@@mode.default l = (global, local), v = (read_write, read, write)]

      val sub : t @ l v -> pos:i -> len:i -> t @ l v [@@zero_alloc]
      val advance : t @ l v -> pos:i -> t @ l v [@@zero_alloc]
      val resize : t @ l v -> len:i -> t @ l v [@@zero_alloc]]

      (** Get and set unboxed integers at a byte offset. *)

      val get_i8 : t @ local read -> i -> I8.t [@@zero_alloc]
      val get_u8 : t @ local read -> i -> U8.t [@@zero_alloc]
      val get_i16 : t @ local read -> i -> I16.t [@@zero_alloc]
      val get_i32 : t @ local read -> i -> I32.t [@@zero_alloc]
      val get_i64 : t @ local read -> i -> I64.t [@@zero_alloc]
      val get_f32 : t @ local read -> i -> F32.t [@@zero_alloc]
      val get_f64 : t @ local read -> i -> F64.t [@@zero_alloc]
      val set_i8 : t @ local write -> i -> I8.t -> unit [@@zero_alloc]
      val set_u8 : t @ local write -> i -> U8.t -> unit [@@zero_alloc]
      val set_i16 : t @ local write -> i -> I16.t -> unit [@@zero_alloc]
      val set_i32 : t @ local write -> i -> I32.t -> unit [@@zero_alloc]
      val set_i64 : t @ local write -> i -> I64.t -> unit [@@zero_alloc]
      val set_f32 : t @ local write -> i -> F32.t -> unit [@@zero_alloc]
      val set_f64 : t @ local write -> i -> F64.t -> unit [@@zero_alloc]
    end

    (** The [Checked] submodule exposes operations that perform bounds checks and raise on
        out-of-bounds inputs. *)
    module Checked : Operations

    (** The [Unchecked] submodule exposes operations that do not perform bounds checks. *)
    module Unchecked : Operations

    [%%template:
    [@@@kind.default k = (base_or_null, bits8, bits16, void)]
    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    (** [with_bigstring b ~f] calls [f] with an untyped buffer of [b]'s backing memory,
        while ensuring that [b] is kept alive for the duration of [f]. *)
    val with_bigstring
      : ('a : k).
      Base_bigstring.t @ local v -> f:(t @ local v -> 'a @ o u) @ local once -> 'a @ o u]
  end
end

module type Buf = sig
  open Definitions
  include Buf_i with type i := I64.t

  module Isize : sig
    include Buf_i with type i := Isize.t and type t = t
  end
end]
