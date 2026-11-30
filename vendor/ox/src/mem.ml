open! Base
open Ox_reexport

module Isize = struct
  module Ptr = Ptr.Isize

  type t = U8.t Ptr.Ext.t

  let[@inline] create address = (Ptr.Ext.create [@inlined]) address
  let null = create #0n
  let[@inline] is_null t = (Ptr.Ext.is_null [@inlined]) t

  external to_i64_for_to_raw_address
    :  t @ immutable local
    -> I64.t
    @@ portable
    = "%identity"
  [@@noalloc]

  let[@inline] to_raw_address (t : t @ immutable local) =
    I64.to_isize_exn (to_i64_for_to_raw_address t)
  ;;

  let[@inline] is_aligned t ~alignment =
    Isize.O.(to_raw_address t land (alignment - #1n) = #0n)
  ;;

  module Expert = struct
    [%%template
    [@@@mode.default u = (aliased, unique), v = (read_write, read, write, immutable)]

    external to_ocaml_value_must_be_valid_block
      : ('a : value_or_null).
      (t[@local_opt]) @ u v -> ('a[@local_opt]) @ u v
      @@ portable
      = "caml_no_bytecode_impl" "caml_native_pointer_to_value"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

    external of_ocaml_block_that_never_moves
      : ('a : value_or_null).
      'a @ local u v -> t @ local u v
      @@ portable
      = "caml_no_bytecode_impl" "caml_native_pointer_of_value"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]]
  end

  include struct
    (* Directly call [caml_alloc_{,local_}string] to create [bytes]s. This serves two
       purposes:
       - We can pass the length as an [isize] without:
         - Needing to choose between [to_int_trunc] and [to_int_exn]
         - Tagging our [len] just to untag it in C
       - We can bypass the check that [0 < len < max_string_length], which is probably
         redundant in the generally unsafe world of [Mem]
    *)

      external%template create_bytes
        :  Isize.t
        -> bytes @ unique
        @@ portable
        = "caml_no_bytecode_impl" "caml_alloc_string"
      [@@alloc heap]

    external%template create_bytes
      :  Isize.t
      -> bytes @ local unique
      @@ portable
      = "caml_no_bytecode_impl" "caml_alloc_local_string"
    [@@noalloc] [@@alloc stack]
  end

  let[@inline] alloc_stack ~len = exclave_
    let bytes @ local unique = (create_bytes [@alloc stack]) len in
    (Expert.of_ocaml_block_that_never_moves [@mode unique]) bytes
  ;;

  let[@inline] compare_address (t1 : t @ immutable local) (t2 : t @ immutable local) =
    I64.of_int (Isize.compare (to_raw_address t1) (to_raw_address t2))
  ;;

  module Compare_address = struct
    external ( = )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ stateless
      = "%int64#_equal"

    external ( <> )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ stateless
      = "%int64#_notequal"

    external ( < )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ stateless
      = "%int64#_lessthan"

    external ( > )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ stateless
      = "%int64#_greaterthan"

    external ( <= )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ stateless
      = "%int64#_lessequal"

    external ( >= )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ stateless
      = "%int64#_greaterequal"
  end

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  external of_ptr
    : ('a : any).
    ('a Ptr.Ext.t[@local_opt]) @ v -> (t[@local_opt]) @ v
    @@ portable
    = "%identity"

  external to_ptr
    : ('a : any).
    (t[@local_opt]) @ v -> ('a Ptr.Ext.t[@local_opt]) @ v
    @@ portable
    = "%identity"]

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let[@inline] add t by =
    (Ptr.Ext.advance [@kind bits8] [@mode l v] [@inlined]) t ~by [@exclave_if_local l]
  ;;]

  let[@inline] sub (t1 : t @ immutable local) (t2 : t @ immutable local) =
    Isize.O.(to_raw_address t1 - to_raw_address t2)
  ;;

  [%%template
  [@@@mode.default v = (read_write, read)]

  external magic_get
    : ('a : any).
    (t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ext_ptr"
  [@@layout_poly]]

  external magic_set
    : ('a : any mod external64).
    t @ local write -> 'a -> unit
    @@ portable
    = "%unsafe_set_ext_ptr"
  [@@layout_poly]

  [%%template
  [@@@kind.default k = (base_or_null, bits8, bits16, void)]
  [@@@mode.default v = (read_write, read, write), o = (many, once), u = (aliased, unique)]

  let[@inline] with_bigstring buf ~f =
    (Ptr.Ext.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f
  ;;]

  let[@inline] get_i8 (t @ local read) : I8.t = (magic_get [@mode read]) t [@nontail]
  let[@inline] set_i8 t x = magic_set t x
  let[@inline] get_u8 (t @ local read) : U8.t = (magic_get [@mode read]) t [@nontail]
  let[@inline] set_u8 t x = magic_set t x
  let[@inline] get_i16 (t @ local read) : I16.t = (magic_get [@mode read]) t [@nontail]
  let[@inline] set_i16 t x = magic_set t x
  let[@inline] get_u16 (t @ local read) : U16.t = (magic_get [@mode read]) t [@nontail]
  let[@inline] set_u16 t x = magic_set t x
  let[@inline] get_i32 (t @ local read) : I32.t = (magic_get [@mode read]) t [@nontail]
  let[@inline] set_i32 t x = magic_set t x
  let[@inline] get_u32 (t @ local read) : U32.t = (magic_get [@mode read]) t [@nontail]
  let[@inline] set_u32 t x = magic_set t x
  let[@inline] get_i64 (t @ local read) : I64.t = (magic_get [@mode read]) t [@nontail]
  let[@inline] set_i64 t x = magic_set t x
  let[@inline] get_u64 (t @ local read) : U64.t = (magic_get [@mode read]) t [@nontail]
  let[@inline] set_u64 t x = magic_set t x

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  external unsafe_globalize : t @ local v -> t @ v @@ portable = "%identity" [@@noalloc]

  (* eta-expand to get [[@@zero_alloc]] *)
  let unsafe_globalize = [%eta1 unsafe_globalize [@mode v]] [@@zero_alloc]]

  external memcpy
    :  dst:t @ local write
    -> src:t @ local read
    -> len:Isize.t
    -> t @ local write
    @@ portable
    = "caml_no_bytecode_impl" "memcpy"
  [@@noalloc]

  let[@inline] copy_nonoverlapping ~src ~dst ~len = ignore (memcpy ~dst ~src ~len : t)

  external memmove
    :  dst:t @ local write
    -> src:t @ local read
    -> len:Isize.t
    -> t @ local write
    @@ portable
    = "caml_no_bytecode_impl" "memmove"
  [@@noalloc]

  let[@inline] copy ~src ~dst ~len = ignore (memmove ~dst ~src ~len : t)

  external memcmp
    :  t @ local read
    -> t @ local read
    -> len:Isize.t
    -> I32.t
    @@ portable
    = "caml_no_bytecode_impl" "memcmp"
  [@@noalloc]

  let[@inline] compare_bytes t1 t2 ~len = memcmp t1 t2 ~len

  external memset
    :  t @ local write
    -> byte:U8.t
    -> len:Isize.t
    -> t @ local write
    @@ portable
    = "caml_no_bytecode_impl" "memset"
  [@@noalloc]

  let[@inline] fill t ~len byte = ignore (memset t ~len ~byte : t)

  external%template copy_to_bytes
    :  dst:bytes @ local write
    -> src:t @ local read
    -> len:Isize.t
    -> bytes @ local write
    @@ portable
    = "caml_no_bytecode_impl" "memcpy"
  [@@noalloc]

  let copy_to_bytes ~src ~dst ~len = ignore (copy_to_bytes ~src ~dst ~len : bytes)

  [%%template
  [@@@alloc.default a @ l = (heap_global, stack_local)]

  let[@inline] get_bytes t ~len =
    (let dst = (create_bytes [@alloc a]) len in
     copy_to_bytes ~src:t ~dst:(borrow_ dst) ~len;
     dst)
    [@exclave_if_stack a]
  [@@zero_alloc_if_stack a]
  ;;

  let[@inline] get_string t ~len =
    ((get_bytes [@alloc a] [@inlined]) t ~len |> Bytes.unique_to_string)
    [@exclave_if_stack a]
  [@@zero_alloc_if_stack a]
  ;;]

  external copy_from_string
    :  dst:t @ local write
    -> src:string @ local read
    -> len:Isize.t
    -> t @ local write
    @@ portable
    = "caml_no_bytecode_impl" "memcpy"
  [@@noalloc]

  let[@inline] copy_from_string ~src ~dst ~len =
    ignore (copy_from_string ~src ~dst ~len : t)
  ;;

  module As_bigstring = struct
    type mem = t
    type t = Base_bigstring.t

    external alloc_bigstring
      :  flags:Isize.t
      -> num_dims:Isize.t
      -> data:mem
      -> len:Isize.t
      -> t
      @@ portable
      = "caml_no_bytecode_impl" "caml_ba_alloc_dims"

    let data : (t, mem) Idx.t = Idx.unsafe_create #8L
    let length : (t, Isize.t) Idx.t = Idx.unsafe_create #40L

    let%template[@inline] create (mem @ l) ~len : _ @ l =
      let mem = unsafe_globalize mem in
      (* We still want this to look like a valid bigstring from the perspective of
         polymorphic functions *)
      let flags = #12n (* [CAML_BA_CHAR] *) in
      (* If [caml_ba_alloc] receives a [NULL] data ptr, it [malloc]s new memory and marks
         the bigstring as OCaml-managed. That's not what we want here, so we give it a
         dummy data ptr in case [is_null t] and then set the data pointer manually. *)
      let buf = alloc_bigstring ~flags ~num_dims:#1n ~data:(create #8n) ~len:#0n in
      Ptr.unsafe_set (Ptr.of_idx buf data) mem;
      (* We could probably pass the intended length to [caml_ba_alloc], even though there
         is not actually valid memory at [data], because [caml_ba_alloc] does not actually
         read the data. Still, out of conservatism, we do not make a promise that there
         are any readable bytes at [data] and set the [len] by hand here, once the data
         pointer is already set to [mem]. *)
      Ptr.unsafe_set (Ptr.of_idx buf length) len;
      (* When [data <> NULL], [caml_ba_alloc] does not change [flags]. Also, proxy is
         [NULL] by default. So we do not need to set any of the other fields. *)
      buf
    [@@alloc a @ l = (stack_local, heap_global)]
    ;;

    let[@inline] create_local mem ~len = exclave_
      (create [@alloc stack] [@inlined]) mem ~len
    ;;
  end

  open Isize.O

  let rec first_nonmatch' t ~pos ~max_pos ~char =
    if pos <= max_pos
       && U8.equal ((get_u8 [@inlined]) ((add [@mode local read] [@inlined]) t pos)) char
    then first_nonmatch' t ~pos:(pos + #1n) ~max_pos ~char
    else pos
  ;;

  let[@inline] first_nonmatch t ~len ~char =
    first_nonmatch' t ~pos:#0n ~max_pos:(len - #1n) ~char
  ;;

  let%template[@alloc a @ m = (heap_global, stack_local)] [@inline] get_head_padded_fixed_string
    ~padding
    t
    ~len
    =
    (let data_begin = (first_nonmatch [@inlined]) t ~len ~char:padding in
     let len = len - data_begin in
     (get_string [@alloc a] [@inlined])
       ((add [@mode local read] [@inlined]) t data_begin)
       ~len [@nontail])
    [@exclave_if_stack a]
  [@@zero_alloc_if_stack a]
  ;;

  let[@inline] set_head_padded_fixed_string ~padding t ~len ~src ~src_len =
    let pad_len = len - src_len in
    (fill [@inlined]) t ~len:pad_len padding;
    (copy_from_string [@inlined])
      ~src
      ~dst:((add [@mode local write] [@inlined]) t pad_len)
      ~len:src_len [@nontail]
  ;;

  let rec last_nonmatch_plus_one ~buf ~len ~char =
    if len > #0n
       && U8.equal
            ((get_u8 [@inlined]) ((add [@mode local read] [@inlined]) buf (len - #1n)))
            char
    then last_nonmatch_plus_one ~buf ~len:(len - #1n) ~char
    else len
  ;;

  let%template[@alloc a @ m = (heap_global, stack_local)] [@inline] get_tail_padded_fixed_string
    ~padding
    t
    ~len
    =
    (let data_len = last_nonmatch_plus_one ~buf:t ~len ~char:padding in
     (get_string [@alloc a] [@inlined]) t ~len:data_len [@nontail])
    [@exclave_if_stack a]
  [@@zero_alloc_if_stack a]
  ;;

  let[@inline] set_tail_padded_fixed_string ~padding t ~len ~src ~src_len =
    let pad_len = len - src_len in
    (fill [@inlined])
      ((add [@mode local write] [@inlined]) t src_len)
      ~len:pad_len
      padding;
    (copy_from_string [@inlined]) ~src ~dst:t ~len:src_len
  ;;

  let memcmp = `use_compare_bytes
  let memcpy = `use_copy_nonoverlapping
  let memmove = `use_copy
  let memset = `use_fill
end

include Isize

let[@inline] is_aligned t ~alignment =
  (is_aligned [@inlined]) t ~alignment:(I64.to_isize_exn alignment)
;;

let[@inline] create address = (create [@inlined]) (I64.to_isize_exn address)

let[@inline] to_raw_address (t : t @ immutable local) =
  I64.of_isize ((to_raw_address [@inlined]) t)
;;

[%%template
[@@@mode.default v = (read_write, read, write)]

external add
  :  (t[@local_opt]) @ v
  -> I64.t
  -> (t[@local_opt]) @ v
  @@ stateless
  = "%int64#_add"]

let[@zero_alloc] sub (t1 : t @ immutable local) (t2 : t @ immutable local) =
  I64.of_isize ((sub [@inlined]) t1 t2)
;;

let[@inline] copy_nonoverlapping ~src ~dst ~len =
  (copy_nonoverlapping [@inlined]) ~src ~dst ~len:(I64.to_isize_exn len)
;;

let[@inline] copy ~src ~dst ~len = (copy [@inlined]) ~src ~dst ~len:(I64.to_isize_exn len)

let[@inline] compare_bytes t1 t2 ~len =
  (compare_bytes [@inlined]) t1 t2 ~len:(I64.to_isize_exn len)
;;

let[@inline] fill t ~len byte = (fill [@inlined]) t ~len:(I64.to_isize_exn len) byte

let[@inline] copy_from_string ~src ~dst ~len =
  (copy_from_string [@inlined]) ~src ~dst ~len:(I64.to_isize_exn len)
;;

let[@inline] copy_to_bytes ~src ~dst ~len =
  (copy_to_bytes [@inlined]) ~src ~dst ~len:(I64.to_isize_exn len)
;;

module As_bigstring = struct
  include As_bigstring

  (* Safe because [i64] and [isize] are the same on native *)
  let length : (t, I64.t) Idx.t = Obj.magic length

  let[@inline] create mem ~len =
    (create [@alloc heap] [@inlined]) mem ~len:(I64.to_isize_exn len)
  ;;

  let[@inline] create_local mem ~len = exclave_
    (create_local [@inlined]) mem ~len:(I64.to_isize_exn len)
  ;;
end

[%%template
[@@@alloc.default a @ m = (heap_global, stack_local)]

let[@inline] get_bytes t ~len =
  (get_bytes [@alloc a] [@inlined]) t ~len:(I64.to_isize_exn len) [@exclave_if_stack a]
;;

let[@inline] get_string t ~len =
  (get_string [@alloc a] [@inlined]) t ~len:(I64.to_isize_exn len) [@exclave_if_stack a]
;;

let[@inline] get_head_padded_fixed_string ~padding t ~len =
  (get_head_padded_fixed_string [@alloc a] [@inlined])
    ~padding
    t
    ~len:(I64.to_isize_exn len) [@exclave_if_stack a]
;;

let[@inline] get_tail_padded_fixed_string ~padding t ~len =
  (get_tail_padded_fixed_string [@alloc a] [@inlined])
    ~padding
    t
    ~len:(I64.to_isize_exn len) [@exclave_if_stack a]
;;]

let[@inline] set_head_padded_fixed_string ~padding t ~len ~src ~src_len =
  (set_head_padded_fixed_string [@inlined])
    ~padding
    t
    ~len:(I64.to_isize_exn len)
    ~src
    ~src_len:(I64.to_isize_exn src_len)
;;

let[@inline] set_tail_padded_fixed_string ~padding t ~len ~src ~src_len =
  (set_tail_padded_fixed_string [@inlined])
    ~padding
    t
    ~len:(I64.to_isize_exn len)
    ~src
    ~src_len:(I64.to_isize_exn src_len)
;;

let[@inline] alloc_stack ~len = exclave_
  (alloc_stack [@inlined]) ~len:(I64.to_isize_exn len)
;;
