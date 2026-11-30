open! Base
open! Ox

type t : bits64 mod external_ many stateless unyielding = Mem.t

let is_aligned t ~alignment = (Mem.is_aligned [@inlined]) t ~alignment
let create address = (Mem.create [@inlined]) address
let to_raw_address t = (Mem.to_raw_address [@inlined]) t
let null = Mem.null
let is_null t = (Mem.is_null [@inlined]) t
let compare_address t t' = (Mem.compare_address [@inlined]) t t'

module Compare_address = struct
  external ( = )
    :  t @ immutable local
    -> t @ immutable local
    -> bool
    @@ portable
    = "%int64#_equal"

  external ( <> )
    :  t @ immutable local
    -> t @ immutable local
    -> bool
    @@ portable
    = "%int64#_notequal"

  external ( < )
    :  t @ immutable local
    -> t @ immutable local
    -> bool
    @@ portable
    = "%int64#_lessthan"

  external ( > )
    :  t @ immutable local
    -> t @ immutable local
    -> bool
    @@ portable
    = "%int64#_greaterthan"

  external ( <= )
    :  t @ immutable local
    -> t @ immutable local
    -> bool
    @@ portable
    = "%int64#_lessequal"

  external ( >= )
    :  t @ immutable local
    -> t @ immutable local
    -> bool
    @@ portable
    = "%int64#_greaterequal"
end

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
  = "%identity"

external add
  :  (t[@local_opt]) @ v
  -> I64.t
  -> (t[@local_opt]) @ v
  @@ stateless
  = "%int64#_add"]

let sub t1 t2 = (Mem.sub [@inlined]) t1 t2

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

let with_bigstring buf ~f = (Mem.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f]

[%%template
[@@@mode.default v = (read_write, read, write)]

let unsafe_globalize t = (Mem.unsafe_globalize [@mode v] [@inlined]) t]

let get_i8 t = (Mem.get_i8 [@inlined]) t
let get_u8 t = (Mem.get_u8 [@inlined]) t
let set_i8 t x = (Mem.set_i8 [@inlined]) t x
let set_u8 t x = (Mem.set_u8 [@inlined]) t x
let get_i16 t = (Mem.get_i16 [@inlined]) t
let get_u16 t = (Mem.get_u16 [@inlined]) t
let set_i16 t x = (Mem.set_i16 [@inlined]) t x
let set_u16 t x = (Mem.set_u16 [@inlined]) t x
let get_i32 t = (Mem.get_i32 [@inlined]) t
let get_u32 t = (Mem.get_u32 [@inlined]) t
let set_i32 t x = (Mem.set_i32 [@inlined]) t x
let set_u32 t x = (Mem.set_u32 [@inlined]) t x
let get_i64 t = (Mem.get_i64 [@inlined]) t
let get_u64 t = (Mem.get_u64 [@inlined]) t
let set_i64 t x = (Mem.set_i64 [@inlined]) t x
let set_u64 t x = (Mem.set_u64 [@inlined]) t x

let copy_nonoverlapping ~src ~dst ~len =
  (Mem.copy_nonoverlapping [@inlined]) ~src ~dst ~len
;;

let copy ~src ~dst ~len = (Mem.copy [@inlined]) ~src ~dst ~len
let compare_bytes t1 t2 ~len = (Mem.compare_bytes [@inlined]) t1 t2 ~len
let fill t ~len byte = (Mem.fill [@inlined]) t ~len byte
let copy_from_string ~src ~dst ~len = (Mem.copy_from_string [@inlined]) ~src ~dst ~len
let copy_to_bytes ~src ~dst ~len = (Mem.copy_to_bytes [@inlined]) ~src ~dst ~len

let%template[@alloc a @ m = (heap_global, stack_local)] get_bytes t ~len =
  (Mem.get_bytes [@alloc a] [@inlined]) t ~len [@exclave_if_stack a]
;;

let%template[@alloc a @ m = (heap_global, stack_local)] get_string t ~len =
  (Mem.get_string [@alloc a] [@inlined]) t ~len [@exclave_if_stack a]
;;

let%template[@alloc a @ m = (heap_global, stack_local)] get_head_padded_fixed_string
  ~padding
  t
  ~len
  =
  (Mem.get_head_padded_fixed_string [@alloc a] [@inlined])
    ~padding
    t
    ~len [@exclave_if_stack a]
;;

let set_head_padded_fixed_string ~padding t ~len ~src ~src_len =
  (Mem.set_head_padded_fixed_string [@inlined]) ~padding t ~len ~src ~src_len
;;

let%template[@alloc a @ m = (heap_global, stack_local)] get_tail_padded_fixed_string
  ~padding
  t
  ~len
  =
  (Mem.get_tail_padded_fixed_string [@alloc a] [@inlined])
    ~padding
    t
    ~len [@exclave_if_stack a]
;;

let set_tail_padded_fixed_string ~padding t ~len ~src ~src_len =
  (Mem.set_tail_padded_fixed_string [@inlined]) ~padding t ~len ~src ~src_len
;;

module As_bigstring = struct
  type t = Mem.As_bigstring.t

  let create mem ~len = (Mem.As_bigstring.create [@inlined]) mem ~len

  let%template create_local mem ~len =
    (Mem.As_bigstring.create_local [@inlined]) mem ~len [@exclave_if_local local]
  ;;

  let data = Mem.As_bigstring.data
  let length = Mem.As_bigstring.length
end

let memcmp = Mem.memcmp [@@alert "-renamed_cstring_functions"]
let memcpy = Mem.memcpy [@@alert "-renamed_cstring_functions"]
let memmove = Mem.memmove [@@alert "-renamed_cstring_functions"]
let memset = Mem.memset [@@alert "-renamed_cstring_functions"]

module Isize = struct
  type t : bits64 mod external_ many stateless unyielding = Mem.Isize.t

  let is_aligned t ~alignment = (Mem.Isize.is_aligned [@inlined]) t ~alignment
  let create address = (Mem.Isize.create [@inlined]) address
  let to_raw_address t = (Mem.Isize.to_raw_address [@inlined]) t
  let null = Mem.Isize.null
  let is_null t = (Mem.Isize.is_null [@inlined]) t
  let compare_address t t' = (Mem.Isize.compare_address [@inlined]) t t'

  module Compare_address = struct
    external ( = )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ portable
      = "%int64#_equal"

    external ( <> )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ portable
      = "%int64#_notequal"

    external ( < )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ portable
      = "%int64#_lessthan"

    external ( > )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ portable
      = "%int64#_greaterthan"

    external ( <= )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ portable
      = "%int64#_lessequal"

    external ( >= )
      :  t @ immutable local
      -> t @ immutable local
      -> bool
      @@ portable
      = "%int64#_greaterequal"
  end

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

  let add t by = (Mem.Isize.add [@mode l v] [@inlined]) t by [@exclave_if_local l]]

  let sub t1 t2 = (Mem.Isize.sub [@inlined]) t1 t2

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

  let with_bigstring buf ~f =
    (Mem.Isize.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  let unsafe_globalize t = (Mem.Isize.unsafe_globalize [@mode v] [@inlined]) t]

  let get_i8 t = (Mem.Isize.get_i8 [@inlined]) t
  let get_u8 t = (Mem.Isize.get_u8 [@inlined]) t
  let set_i8 t x = (Mem.Isize.set_i8 [@inlined]) t x
  let set_u8 t x = (Mem.Isize.set_u8 [@inlined]) t x
  let get_i16 t = (Mem.Isize.get_i16 [@inlined]) t
  let get_u16 t = (Mem.Isize.get_u16 [@inlined]) t
  let set_i16 t x = (Mem.Isize.set_i16 [@inlined]) t x
  let set_u16 t x = (Mem.Isize.set_u16 [@inlined]) t x
  let get_i32 t = (Mem.Isize.get_i32 [@inlined]) t
  let get_u32 t = (Mem.Isize.get_u32 [@inlined]) t
  let set_i32 t x = (Mem.Isize.set_i32 [@inlined]) t x
  let set_u32 t x = (Mem.Isize.set_u32 [@inlined]) t x
  let get_i64 t = (Mem.Isize.get_i64 [@inlined]) t
  let get_u64 t = (Mem.Isize.get_u64 [@inlined]) t
  let set_i64 t x = (Mem.Isize.set_i64 [@inlined]) t x
  let set_u64 t x = (Mem.Isize.set_u64 [@inlined]) t x

  let copy_nonoverlapping ~src ~dst ~len =
    (Mem.Isize.copy_nonoverlapping [@inlined]) ~src ~dst ~len
  ;;

  let copy ~src ~dst ~len = (Mem.Isize.copy [@inlined]) ~src ~dst ~len
  let compare_bytes t1 t2 ~len = (Mem.Isize.compare_bytes [@inlined]) t1 t2 ~len
  let fill t ~len byte = (Mem.Isize.fill [@inlined]) t ~len byte

  let copy_from_string ~src ~dst ~len =
    (Mem.Isize.copy_from_string [@inlined]) ~src ~dst ~len
  ;;

  let copy_to_bytes ~src ~dst ~len = (Mem.Isize.copy_to_bytes [@inlined]) ~src ~dst ~len

  let%template[@alloc a @ m = (heap_global, stack_local)] get_bytes t ~len =
    (Mem.Isize.get_bytes [@alloc a] [@inlined]) t ~len [@exclave_if_stack a]
  ;;

  let%template[@alloc a @ m = (heap_global, stack_local)] get_string t ~len =
    (Mem.Isize.get_string [@alloc a] [@inlined]) t ~len [@exclave_if_stack a]
  ;;

  let%template[@alloc a @ m = (heap_global, stack_local)] get_head_padded_fixed_string
    ~padding
    t
    ~len
    =
    (Mem.Isize.get_head_padded_fixed_string [@alloc a] [@inlined])
      ~padding
      t
      ~len [@exclave_if_stack a]
  ;;

  let set_head_padded_fixed_string ~padding t ~len ~src ~src_len =
    (Mem.Isize.set_head_padded_fixed_string [@inlined]) ~padding t ~len ~src ~src_len
  ;;

  let%template[@alloc a @ m = (heap_global, stack_local)] get_tail_padded_fixed_string
    ~padding
    t
    ~len
    =
    (Mem.Isize.get_tail_padded_fixed_string [@alloc a] [@inlined])
      ~padding
      t
      ~len [@exclave_if_stack a]
  ;;

  let set_tail_padded_fixed_string ~padding t ~len ~src ~src_len =
    (Mem.Isize.set_tail_padded_fixed_string [@inlined]) ~padding t ~len ~src ~src_len
  ;;

  module As_bigstring = struct
    type t = Mem.Isize.As_bigstring.t

    let create mem ~len = (Mem.Isize.As_bigstring.create [@inlined]) mem ~len

    let%template create_local mem ~len =
      (Mem.Isize.As_bigstring.create_local [@inlined]) mem ~len [@exclave_if_local local]
    ;;

    let data = Mem.Isize.As_bigstring.data
    let length = Mem.Isize.As_bigstring.length
  end

  let memcmp = Mem.Isize.memcmp [@@alert "-renamed_cstring_functions"]
  let memcpy = Mem.Isize.memcpy [@@alert "-renamed_cstring_functions"]
  let memmove = Mem.Isize.memmove [@@alert "-renamed_cstring_functions"]
  let memset = Mem.Isize.memset [@@alert "-renamed_cstring_functions"]
  let alloc_stack ~len = exclave_ (Mem.Isize.alloc_stack [@inlined]) ~len
end

let alloc_stack ~len = exclave_ (Mem.alloc_stack [@inlined]) ~len
