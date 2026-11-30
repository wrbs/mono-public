open! Base
open! Ox_kernel

module Definitions = struct
  type%template ('a : k) pair =
    { fst : 'a
    ; snd : 'a
    }
  [@@deriving sexp ~unboxed ~stackify]
  [@@kind k = (value, value & value, bits64, bits64 & bits64)]

  type%template ('a : k) mut_pair =
    { mutable fst : 'a
    ; mutable snd : 'a
    }
  [@@deriving sexp ~unboxed ~stackify] [@@kind k = (value, bits64, bits64 & bits64)]

  type ('a : bits64) ref = { mutable contents : 'a } [@@deriving sexp ~stackify]

  module type Native = sig
    val n : Native_witness_kernel.t
  end

  module type S = sig
    type ('a : any) t : any
    type ('a : any mod separable) array
    type bytes

    [%%template:
    [@@@alloc.default _ @ l = (heap_global, stack_local)]

    (** Clearly, these functions are only safe if the closure [f] uses the allocated value
        and the pointer into it [@ local]. However, we're just using this to write tests,
        including tests of functions that accept the pointer [@ global], so we just rely
        on the tests being written in ways that only use the pointers safely. *)

    val with_bytes : string -> (#(bytes * u8 t) @ l -> 'b) @ local -> 'b

    val with_array
      : ('a : k mod external64 non_float) 'b.
      'a iarray -> ('a t @ l -> 'b) @ local -> 'b
    [@@kind k = (base, bits8, bits16)]

    val with_pair
      : ('a : k).
      fst:'a -> snd:'a -> (#(('a pair#[@kind k]) * 'a t) @ l -> 'b) @ local -> 'b
    [@@kind k = (bits64, bits64 & bits64)]]
  end

  module type S_with_imm = sig
    include S with type ('a : any mod separable) array := 'a array and type bytes := bytes

    module Imm :
      S with type ('a : any mod separable) array := 'a iarray and type bytes := string

    [%%template:
    [@@@alloc.default _ @ l = (heap_global, stack_local)]

    val with_ref : ('a : bits64). 'a -> (#('a ref * 'a t) @ l -> 'b) @ local -> 'b]
  end
end

module type Alloc = sig
  module Definitions = Definitions

  include module type of struct
    include Definitions
  end

  [%%template:
  [@@@kind.default k = (value, bits64, bits64 & bits64)]

  val boxed_pair : ('a : k). unit -> (('a pair[@kind k]), ('a pair#[@kind k])) Boxed.t

  val boxed_mut_pair
    : ('a : k).
    unit -> (('a mut_pair[@kind k]), ('a mut_pair#[@kind k])) Boxed.t]

  val boxed_ref : ('a : bits64). unit -> ('a ref, 'a ref#) Boxed.t

  module Ext (N : Native) :
    S_with_imm
    with type ('a : any) t := 'a Slice.Ext.t
     and type ('a : any) Imm.t := 'a Slice.Ext.Imm.t

  module Val :
    S_with_imm
    with type ('a : any) t := 'a Slice.t
     and type ('a : any) Imm.t := 'a Slice.Imm.t
end
