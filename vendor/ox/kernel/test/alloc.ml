open! Base
open! Ox_kernel
module Definitions = Alloc_intf.Definitions
include Definitions

[%%template
[@@@kind.default k = (value, bits64, bits64 & bits64)]

let boxed_pair : ('a : k). unit -> (('a pair[@kind k]), ('a pair#[@kind k])) Boxed.t =
  fun () -> Obj.magic #()
;;

let boxed_mut_pair
  : ('a : k). unit -> (('a mut_pair[@kind k]), ('a mut_pair#[@kind k])) Boxed.t
  =
  fun () -> Obj.magic #()
;;]

let boxed_ref : ('a : bits64). unit -> ('a ref, 'a ref#) Boxed.t = fun () -> Obj.magic #()

let%template sexp_of_ref sexp_of_a ({ contents } @ l) : _ @ l =
  sexp_of_a contents [@exclave_if_stack a]
[@@alloc a @ l = (heap_global, stack_local)]
;;

external unsafe_blit
  : ('a : any mod external64 separable).
  src:('a array[@local_opt])
  -> src_pos:int
  -> dst:('a array[@local_opt])
  -> dst_pos:int
  -> len:int
  -> unit
  @@ portable
  = "%arrayblit"
[@@layout_poly]

module type Array_arg = sig
  type ('a : any mod separable) t

  [%%template:
  [@@@mode.default l = (global, local)]

  val of_array : ('a : any mod separable). 'a array @ l -> 'a t @ l]
end

module Array_arg : Array_arg with type ('a : any mod separable) t = 'a array = struct
  include Array

  [%%template
  [@@@mode.default l = (global, local)]

  external of_array : ('a : any mod separable). 'a array @ l -> 'a t @ l = "%identity"]
end

module Iarray_arg : Array_arg with type ('a : any mod separable) t = 'a iarray = struct
  include Iarray

  [%%template
  [@@@mode.default l = (global, local)]

  (* This is safe as long as we only use the resulting [iarray] to distribute immutable
     pointers. *)
  external of_array : ('a : any mod separable). 'a array @ l -> 'a t @ l = "%identity"]
end

module type Bytes_arg = sig
  type t

  [%%template:
  [@@@mode.default l = (global, local)]

  val of_bytes : bytes @ l -> t @ l]
end

module Bytes_arg : Bytes_arg with type t = bytes = struct
  include Bytes

  [%%template
  [@@@mode.default l = (global, local)]

  let of_bytes (t : bytes @ l) = t]
end

(** Requires that the bytes passed to [of_bytes] is never mutated *)
module String_arg : Bytes_arg with type t = string = struct
  include String

  [%%template
  [@@@mode.default l = (global, local)]

  (* This is safe as long as we only use the resulting [string] to distribute immutable
     pointers to the tests.

     In JSOO, whether [string]s and [bytes] are represented identically depends on the
     value of [JAVASCRIPT_STRING_REPRESENTATION] during compilation, so we can't just use
     [%identity]. *)
  let of_bytes (bytes @ l) =
    Bytes.unsafe_to_string ~no_mutation_while_string_reachable:bytes [@exclave_if_local l]
  ;;]
end

module type%template [@kind k = (value_or_null & bits64, bits64)] Slice_arg = sig end

external iarray_to_array
  : ('a : any mod separable).
  ('a iarray[@local_opt]) -> ('a array[@local_opt])
  = "%identity"

module Mk_val
    (A : Array_arg)
    (B : Bytes_arg)
    (I : sig
       type ('a : value_or_null, 'b : any) t : bits64
     end)
    (P : sig
       type ('a : any) t : value_or_null & bits64

       [%%template:
       [@@@mode.default l = (global, local)]

       val of_box : ('a : value) ('b : any). ('a, 'b) Boxed.t -> 'a @ l -> 'b t @ l

       val deepen
         : ('a : any) ('b : any).
         'a t @ l
         -> f:(('c : value_or_null). ('c, 'a) I.t -> ('c, 'b) I.t) @ local once
         -> 'b t @ l

       val unsafe_get : ('a : k). 'a t @ l -> 'a @ l
       [@@kind k = (bits64 & bits64, (_ : (_ : (bits64 & bits64) & (bits64 & bits64))))]]
     end)
    (S : sig
       type ('a : any) t : (value_or_null & bits64) & word

       [%%template:
       [@@@mode.default l = (global, local)]

       val of_array : ('a : k mod non_float). 'a A.t @ l -> 'a t @ l
       [@@kind k = (base_or_null, bits8, bits16)]

       val of_bytes : B.t @ l -> u8 t @ l
       val unsafe_of_ptr : ('a : any). 'a P.t @ l -> len:i64 -> 'a t @ l]
     end) =
struct
  [%%template
  [@@@alloc.default a @ l = (heap_global, stack_local)]

  let with_bytes str f =
    let buf = (Bytes.create [@alloc a]) (String.length str) in
    Bytes.blito ~src:(Bytes.unsafe_of_string_promise_no_mutation str) ~dst:buf ();
    let buf = (B.of_bytes [@mode l]) buf in
    let x = f #(buf, (S.of_bytes [@mode l]) buf) in
    x
  ;;

  let with_array (type a : k mod external64 non_float) (arr : a iarray) f =
    let arr = iarray_to_array arr in
    let len = Array.length arr in
    let arr =
      if len = 0
      then A.of_array [||]
      else (
        let dst = (Array.create [@alloc a]) ~len arr.(0) in
        unsafe_blit ~src:arr ~src_pos:0 ~dst ~dst_pos:0 ~len;
        (A.of_array [@mode l]) dst)
    in
    let x = f ((S.of_array [@kind k] [@mode l]) arr) in
    x
  [@@kind k = (base, bits8, bits16)]
  ;;

  let with_pair (type a : k) ~(fst : a) ~(snd : a) f =
    let pair_boxed : (a pair[@kind k]) @ l = { fst; snd } in
    let ptr : (a pair#[@kind k]) P.t @ l =
      (P.of_box [@mode l]) ((boxed_pair [@kind k]) ()) pair_boxed
    in
    let pair = (P.unsafe_get [@kind k & k] [@mode l]) ptr in
    let ptr =
      (* To abstract over deepening either a mutable or an immutable index, we must resort
         to magic. We could also imagine (still unsafely) converting between [idx] and
         [I.t] via [I.{to,unsafe_of}_i64], but the latter functions are native-only. *)
      (P.deepen [@mode l])
        ~f:(fun idx ->
          let idx : (_, (a pair#[@kind k])) idx =
            Obj.magic (idx : (_, (a pair#[@kind k])) I.t)
          in
          (Obj.magic ((.idx_mut(idx).#fst) : (_, a) idx) : (_, a) I.t))
        ptr
    in
    let x = f #(pair, (S.unsafe_of_ptr [@mode l]) ptr ~len:#1L) in
    x
  [@@kind k = (bits64, bits64 & bits64)]
  ;;]
end

module Val = struct
  include
    Mk_val (Array_arg) (Bytes_arg) (Idx)
      (struct
        include Ptr

        [%%template
        [@@@mode.default l = (global, local)]

        [@@@kind.default
          k = (bits64 & bits64, (_ : (_ : (bits64 & bits64) & (bits64 & bits64))))]

        let[@inline] unsafe_get (type a : k) (t : a t @ l) =
          Ptr.unsafe_get t [@exclave_if_local l]
        ;;]
      end)
      (Slice)

  module Imm =
    Mk_val (Iarray_arg) (String_arg) (Idx.Imm)
      (struct
        include Ptr.Imm

        [%%template
        [@@@mode.default l = (global, local)]

        [@@@kind.default
          k = (bits64 & bits64, (_ : (_ : (bits64 & bits64) & (bits64 & bits64))))]

        let[@inline] unsafe_get (type a : k) (t : a t @ l) =
          Ptr.Imm.unsafe_get t [@exclave_if_local l]
        ;;]
      end)
      (struct
        include Slice.Imm

        [%%template
        [@@@mode.default l = (global, local)]

        let of_bytes = (of_string [@mode l])

        let of_array = (of_iarray [@kind k] [@mode l])
        [@@kind k = (base_or_null, bits8, bits16)]
        ;;]
      end)

  [%%template
  [@@@alloc.default a @ l = (heap_global, stack_local)]

  let with_ref val_ f =
    let ref @ l = { contents = val_ } in
    let ptr =
      ref
      |> (Ptr.of_box [@mode l]) (boxed_ref ())
      |> (Ptr.deepen [@mode l]) ~f:(fun idx -> (.idx_mut(idx).#contents))
    in
    let x = f #(ref, (Slice.unsafe_of_ptr [@mode l]) ptr ~len:#1L) in
    x
  ;;]
end

(* Minimal external allocation support for testing, avoiding a direct dependency on the
   [Ext_allocator] OCaml module. We define local externals that bind to the same
   underlying C functions ([malloc], [free_sized], etc.). We use [Ox.Ptr.Ext] to represent
   untyped external pointers instead of [Mem]. *)
module Ext_allocator (N : Native) : sig
  type t : bits64

  val alloc : ?tag:int -> len:i64 -> unit -> t
  val free : t -> len:i64 -> unit
  val as_value : ('a : value_or_null). t -> 'a

  module Bytes : sig
    type t : bits64

    val aligned_alloc : size:i64 -> t
    val aligned_free : t -> size:i64 -> unit
    val as_bytes : t -> bytes
  end
end = struct
  include N
  open I64.O

  type t = i64 Ptr.Ext.t

  external native_malloc : size:i64 -> t @@ portable = "caml_no_bytecode_impl" "malloc"
  [@@noalloc]

  external native_free_sized
    :  t
    -> size:i64
    -> vnit
    @@ portable
    = "caml_no_bytecode_impl" "free_sized"
  [@@noalloc]

  external as_value
    : ('a : value_or_null).
    t -> 'a
    @@ portable
    = "caml_no_bytecode_impl" "caml_native_pointer_to_value"
  [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

  let initialize_header ~len ?(tag = Obj.abstract_tag) ptr =
    let tag = I64.of_int tag in
    let color = #3L (* [Caml_black/NOT_MARKABLE] *) in
    let wosize = len in
    let header = tag lor (color lsl 8) lor (wosize lsl 10) in
    Ptr.Ext.unsafe_set ptr header
  ;;

  let initialize_ocaml_heap_block ?tag ptr len : t =
    initialize_header ~len ?tag ptr;
    (Ptr.Ext.advance [@kind bits64]) ptr ~by:#1L
  ;;

  let size len = (len + #1L) lsl 3

  let alloc ?tag ~len () =
    assert (I64.is_positive len);
    let pointer = native_malloc ~size:(size len) in
    initialize_ocaml_heap_block ?tag pointer len
  ;;

  let extract_allocation_pointer ptr =
    (* Advance back by one word to get back to the header *)
    (Ptr.Ext.advance [@kind bits64]) ~by:(-#1L) ptr
  ;;

  let free ptr ~len =
    assert (I64.is_positive len);
    let ptr = extract_allocation_pointer ptr in
    let #() = native_free_sized ptr ~size:(size len) in
    ()
  ;;

  module Bytes = struct
    type t = u8 Ptr.Ext.t

    external native_aligned_alloc
      :  alignment:i64
      -> size:i64
      -> t
      @@ portable
      = "caml_no_bytecode_impl" "aligned_alloc"
    [@@noalloc]

    external native_aligned_free_sized
      :  t
      -> alignment:i64
      -> size:i64
      -> vnit
      @@ portable
      = "caml_no_bytecode_impl" "free_aligned_sized"
    [@@noalloc]

    let word = #8L
    let round_up ~size ~alignment = (size + (alignment - #1L)) land lnot (alignment - #1L)
    let payload_size ~size = round_up ~size:(size + #1L) ~alignment:word

    let allocation_size ~payload_size ~alignment =
      round_up ~size:(alignment + payload_size) ~alignment
    ;;

    let alignment = #8L

    let aligned_alloc ~size =
      assert (I64.is_positive size);
      assert (alignment >= #8L);
      assert (I64.is_pow2 alignment);
      let payload_size = payload_size ~size in
      let alloc_size = allocation_size ~payload_size ~alignment in
      let alloc_ptr = native_aligned_alloc ~alignment ~size:alloc_size in
      let payload_ptr = (Ptr.Ext.advance [@kind bits8]) alloc_ptr ~by:alignment in
      (* Initialize header *)
      let header_ptr = (Ptr.Ext.advance [@kind bits8]) payload_ptr ~by:(-word) in
      let len = payload_size lsr 3 in
      initialize_header (Ptr.Ext.reinterpret_kind n header_ptr) ~len ~tag:Obj.string_tag;
      (* Initialize footer (padding byte that encodes the string length) *)
      let footer_ptr =
        (Ptr.Ext.advance [@kind bits8]) payload_ptr ~by:(payload_size - word)
      in
      let length_byte = word - #1L - (size land (word - #1L)) in
      let length_word = length_byte lsl 56 in
      Ptr.Ext.unsafe_set (Ptr.Ext.reinterpret_kind n footer_ptr) length_word;
      payload_ptr
    ;;

    let aligned_free ptr ~size =
      let payload_size = payload_size ~size in
      let alloc_size = allocation_size ~payload_size ~alignment in
      let alloc_ptr = (Ptr.Ext.advance [@kind bits8]) ptr ~by:(-alignment) in
      let #() = native_aligned_free_sized alloc_ptr ~alignment ~size:alloc_size in
      ()
    ;;

    let as_bytes ptr : bytes = as_value (Ptr.Ext.reinterpret_kind n ptr)
  end
end

module Mk_ext
    (A : Array_arg)
    (B : Bytes_arg)
    (P : sig
       type ('a : any) t : bits64

       [%%template:
       [@@@mode.default l = (global, local)]

       val reinterpret_kind
         : ('a : any) ('b : any).
         Native_witness_kernel.t -> 'a t @ l -> 'b t @ l

       val unsafe_get : ('a : k). 'a t @ l -> 'a @ l
       [@@kind k = (bits64 & bits64, (_ : (_ : (bits64 & bits64) & (bits64 & bits64))))]]
     end)
    (S : sig
       type ('a : any) t : bits64 & word

       [%%template:
       [@@@mode.default l = (global, local)]

       val unsafe_of_ptr : ('a : any). 'a P.t @ l -> len:i64 -> 'a t @ l
       val ptr : ('a : any). 'a t @ l -> 'a P.t @ l]
     end)
    (N : Native) =
struct
  module Ext_allocator = Ext_allocator (N)
  open N

  external native_pointer_of_value
    : ('a : value_or_null) ('b : any).
    'a @ local -> 'b P.t
    @@ portable
    = "caml_no_bytecode_impl" "caml_native_pointer_of_value"
  [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

  [%%template
  [@@@alloc a @ l = (heap_global, stack_local)]

  let of_value (v @ l) ~len @ l = native_pointer_of_value v |> S.unsafe_of_ptr ~len
  [@@mode l]
  ;;

  [@@@alloc.default a]

  let with_bytes str f =
    let size = String.length str |> I64.of_int in
    let buf, cleanup =
      if I64.O.(size > #0L)
      then (
        let ext = Ext_allocator.Bytes.aligned_alloc ~size in
        let buf = Ext_allocator.Bytes.as_bytes ext in
        Bytes.blito ~src:(Bytes.unsafe_of_string_promise_no_mutation str) ~dst:buf ();
        buf, fun () -> Ext_allocator.Bytes.aligned_free ext ~size)
      else
        (* Empty [bytes] points to the single empty value in the data section *)
        Bytes.create 0, fun () -> ()
    in
    let buf = (B.of_bytes [@mode l]) buf in
    let x = f #(buf, (of_value [@mode l]) buf ~len:(String.length str |> I64.of_int)) in
    cleanup ();
    x
  ;;

  let with_array (type a : k mod external64) (src : a iarray) f =
    let src = iarray_to_array src in
    let len = Array.length src in
    if len = 0
    then
      (* Empty [array] points to the single empty value in the data section *)
      f ((of_value [@mode l]) ((A.of_array [@mode l]) [||]) ~len:#0L) [@nontail]
    else (
      let len =
        I64.O.(
          ((I64.of_int len * (Ptr.array_element_size_in_bytes [@kind k]) (Ptr.null ()))
           + #7L)
          / #8L)
      in
      (* Note well: Each layout of unboxed number array has a distinct tag. For arrays
         with elements at least one word wide, these tags are just for the debugger. But
         for e.g. [int32# array]s, the tag is also supposed to contain information needed
         for computing the array length. This means that for [Array.length arr] to be
         meaningful, we need to correctly preserve the tag in the externally-allocated
         header. *)
      let ext = Ext_allocator.alloc ~tag:(src |> Obj.repr |> Obj.tag) ~len () in
      let x =
        let arr : a array = Ext_allocator.as_value ext in
        (* Make sure the note above is satisfied *)
        assert (Array.length arr = Array.length arr);
        unsafe_blit ~src ~src_pos:0 ~dst:arr ~dst_pos:0 ~len:(Array.length src);
        let arr = (A.of_array [@mode l]) arr in
        f ((of_value [@mode l]) arr ~len:(Array.length src |> I64.of_int)) [@nontail]
      in
      Ext_allocator.free ext ~len;
      x)
  [@@kind k = (base, bits8, bits16)]
  ;;

  let with_pair (type a : k) ~fst ~snd (f : #((a pair#[@kind k]) * a S.t) @ l -> _) =
    let len =
      Sized.create ([||] : (a pair#[@kind k]) array)
      |> Sized.array_element_size_in_bytes
      |> I64.of_int
    in
    let ext = Ext_allocator.alloc ~len () in
    let x =
      let pair : (a mut_pair[@kind k]) = Ext_allocator.as_value ext in
      pair.fst <- fst;
      pair.snd <- snd;
      let pair : (_ pair[@kind k]) = Obj.magic pair in
      let ptr @ l = (of_value [@mode l]) pair ~len:#1L |> (S.ptr [@mode l]) in
      f
        #( (P.unsafe_get [@kind k & k] [@mode l]) ptr
         , (S.unsafe_of_ptr [@mode l]) ((P.reinterpret_kind [@mode l]) n ptr) ~len:#2L )
      [@nontail]
    in
    Ext_allocator.free ext ~len;
    x
  [@@kind k = (bits64, bits64 & bits64)]
  ;;]
end

module Ext (N : Native) = struct
  include
    Mk_ext (Array_arg) (Bytes_arg)
      (struct
        include Ptr.Ext

        [%%template
        [@@@mode.default l = (global, local)]

        [@@@kind.default
          k = (bits64 & bits64, (_ : (_ : (bits64 & bits64) & (bits64 & bits64))))]

        let[@inline] unsafe_get (type a : k) (t : a t @ l) =
          Ptr.Ext.unsafe_get t [@exclave_if_local l]
        ;;]
      end)
      (Slice.Ext)
      (N)

  module Imm =
    Mk_ext (Iarray_arg) (String_arg)
      (struct
        include Ptr.Ext.Imm

        [%%template
        [@@@mode.default l = (global, local)]

        [@@@kind.default
          k = (bits64 & bits64, (_ : (_ : (bits64 & bits64) & (bits64 & bits64))))]

        let[@inline] unsafe_get (type a : k) (t : a t @ l) =
          Ptr.Ext.Imm.unsafe_get t [@exclave_if_local l]
        ;;]
      end)
      (Slice.Ext.Imm)
      (N)

  [%%template
  [@@@alloc.default a @ l = (heap_global, stack_local)]

  let with_ref (type a : bits64) (val_ : a) f =
    let ext = Ext_allocator.alloc ~len:#1L () in
    let x =
      let ref : a ref = Ext_allocator.as_value ext in
      ref.contents <- val_;
      f #(ref, (of_value [@mode l]) ref ~len:#1L) [@nontail]
    in
    Ext_allocator.free ext ~len:#1L;
    x
  ;;]
end
