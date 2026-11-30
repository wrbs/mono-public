open! Base
open! Ox

[%%template
[@@@mode.default v = (read_write, immutable)]

module type [@kind ptr_kind = (value_or_null & bits64, bits64)] S = Addr.S
[@kind ptr_kind] [@mode v]

module type Generic = Addr.Generic [@mode v]
module type External = Addr.External [@mode v]]

module type Mut = Addr.Mut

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

[@@@kind_set.define s_kinds = (s_kinds_non_value, value_or_null, word & value_or_null)]

module Ext = struct
  type ('a : any) t : bits64 mod external_ many stateless unyielding with 'a =
    'a Addr.Ext.t

  type ('a : k) t = 'a t [@@kind k = s_kinds_non_value]

  let[@inline] equal_address a b = (Addr.Ext.equal_address [@inlined]) a b

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  external unsafe_of_ptr
    : ('a : any).
    ('a Ptr.Ext.t[@local_opt]) @ v -> ('a t[@local_opt]) @ v
    @@ portable
    = "%identity"

  external to_ptr
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a Ptr.Ext.t[@local_opt]) @ v
    @@ portable
    = "%identity"

  [@@@mode.default l = (global, local)]

  let of_void x = (Addr.Ext.of_void [@mode l v] [@inlined]) x [@exclave_if_local l]

  let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.t -> ('c, _) Idx.t) =
    (Addr.Ext.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read)]

  external get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ext_ptr"
  [@@layout_poly]]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read)]

  let compare compare_a x y =
    (Addr.Ext.compare [@kind k] [@mode l v] [@inlined]) compare_a x y
  ;;

  let equal equal_a x y = (Addr.Ext.equal [@kind k] [@mode l v] [@inlined]) equal_a x y]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default v = (read_write, read)]
  [@@@alloc.default a @ l = (heap @ global, stack @ local)]

  let sexp_of_t sexp_of_a t =
    (Addr.Ext.sexp_of_t [@kind k] [@mode v] [@alloc a] [@inlined])
      sexp_of_a
      t [@exclave_if_stack a]
  ;;]

  module Imm = struct
    type ('a : any) t : bits64 mod external_ immutable many stateless unyielding with 'a =
      'a Addr.Ext.Imm.t

    type ('a : k) t = 'a t [@@kind k = s_kinds_non_value]

    let[@inline] equal_address a b = (Addr.Ext.Imm.equal_address [@inlined]) a b

    [%%template
    [@@@mode.default v = (read_write, read, write, immutable)]

    external unsafe_of_ptr
      : ('a : any).
      ('a Ptr.Ext.Imm.t[@local_opt]) @ v -> ('a t[@local_opt]) @ v
      @@ portable
      = "%identity"

    external to_ptr
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a Ptr.Ext.Imm.t[@local_opt]) @ v
      @@ portable
      = "%identity"

    [@@@mode.default l = (global, local)]

    let of_void x = (Addr.Ext.Imm.of_void [@mode l v] [@inlined]) x [@exclave_if_local l]

    let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.Imm.t -> ('c, _) Idx.Imm.t) =
      (Addr.Ext.Imm.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read, write, immutable)]

    external get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      @@ portable
      = "%unsafe_get_ext_ptr_imm"
    [@@layout_poly]]

    [%%template
    [@@@kind.default k = s_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read)]

    let compare compare_a x y =
      (Addr.Ext.Imm.compare [@kind k] [@mode l v] [@inlined]) compare_a x y
    ;;

    let equal equal_a x y =
      (Addr.Ext.Imm.equal [@kind k] [@mode l v] [@inlined]) equal_a x y
    ;;]

    [%%template
    [@@@kind.default k = s_kinds]
    [@@@mode.default v = (read_write, read)]
    [@@@alloc.default a @ l = (heap @ global, stack @ local)]

    let sexp_of_t sexp_of_a t =
      (Addr.Ext.Imm.sexp_of_t [@kind k] [@mode v] [@alloc a] [@inlined])
        sexp_of_a
        t [@exclave_if_stack a]
    ;;]
  end

  external set
    : ('a : any mod external64).
    ('a t[@local_opt]) @ write -> 'a -> unit
    @@ portable
    = "%unsafe_set_ext_ptr"
  [@@layout_poly]

  [%%template
  [@@@kind.default k = s_kinds]

  let swap a b = (Addr.Ext.swap [@kind k] [@inlined]) a b]

  [%%template
  [@@@mode.default l = (global, local)]

  let of_imm imm = (Addr.Ext.of_imm [@mode l] [@inlined]) imm [@exclave_if_local l]]
end

type ('a : any) t : (value_or_null & bits64) mod many stateless unyielding with 'a =
  'a Addr.t

type ('a : k) t = 'a t [@@kind k = s_kinds_non_value]

[%%template
[@@@mode.default v = (read_write, read, write)]

external unsafe_of_ptr
  : ('a : any).
  ('a Ptr.t[@local_opt]) @ v -> ('a t[@local_opt]) @ v
  @@ portable
  = "%identity"

external to_ptr
  : ('a : any).
  ('a t[@local_opt]) @ v -> ('a Ptr.t[@local_opt]) @ v
  @@ portable
  = "%identity"

[@@@mode.default l = (global, local)]

let of_void x = (Addr.of_void [@mode l v] [@inlined]) x [@exclave_if_local l]

let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.t -> ('c, _) Idx.t) =
  (Addr.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
;;

let of_ext t = (Addr.of_ext [@mode l v] [@inlined]) t [@exclave_if_local l]
let to_ext t = (Addr.to_ext [@mode l v] [@inlined]) t [@exclave_if_local l]
let of_idx obj idx = (Addr.of_idx [@mode l v] [@inlined]) obj idx [@exclave_if_local l]]

[%%template
[@@@mode.default v = (read_write, read)]

external get
  : ('a : any).
  ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
  @@ portable
  = "%unsafe_get_ptr"
[@@layout_poly]]

[%%template
[@@@kind.default k = s_kinds]
[@@@mode.default l = (global, local), v = (read_write, read)]

let compare compare_a x y = (Addr.compare [@kind k] [@mode l v] [@inlined]) compare_a x y
let equal equal_a x y = (Addr.equal [@kind k] [@mode l v] [@inlined]) equal_a x y]

[%%template
[@@@kind.default k = s_kinds]
[@@@mode.default v = (read_write, read)]
[@@@alloc.default a @ l = (heap @ global, stack @ local)]

let sexp_of_t sexp_of_a t =
  (Addr.sexp_of_t [@kind k] [@mode v] [@alloc a] [@inlined])
    sexp_of_a
    t [@exclave_if_stack a]
;;]

module Imm = struct
  type ('a : any)
       t :
       (value_or_null & bits64) mod immutable many stateless unyielding with 'a =
    'a Addr.Imm.t

  type ('a : k) t = 'a t [@@kind k = s_kinds_non_value]

  [%%template
  [@@@mode.default v = (read_write, read, write, immutable)]

  external unsafe_of_ptr
    : ('a : any).
    ('a Ptr.Imm.t[@local_opt]) @ v -> ('a t[@local_opt]) @ v
    @@ portable
    = "%identity"

  external to_ptr
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a Ptr.Imm.t[@local_opt]) @ v
    @@ portable
    = "%identity"

  [@@@mode.default l = (global, local)]

  let of_void x = (Addr.Imm.of_void [@mode l v] [@inlined]) x [@exclave_if_local l]

  let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.Imm.t -> ('c, _) Idx.Imm.t) =
    (Addr.Imm.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
  ;;

  let of_ext t = (Addr.Imm.of_ext [@mode l v] [@inlined]) t [@exclave_if_local l]
  let to_ext t = (Addr.Imm.to_ext [@mode l v] [@inlined]) t [@exclave_if_local l]

  let of_idx obj idx =
    (Addr.Imm.of_idx [@mode l v] [@inlined]) obj idx [@exclave_if_local l]
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write, immutable)]

  external get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ptr_imm"
  [@@layout_poly]]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read)]

  let compare compare_a x y =
    (Addr.Imm.compare [@kind k] [@mode l v] [@inlined]) compare_a x y
  ;;

  let equal equal_a x y = (Addr.Imm.equal [@kind k] [@mode l v] [@inlined]) equal_a x y]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default v = (read_write, read)]
  [@@@alloc.default a @ l = (heap @ global, stack @ local)]

  let sexp_of_t sexp_of_a t =
    (Addr.Imm.sexp_of_t [@kind k] [@mode v] [@alloc a] [@inlined])
      sexp_of_a
      t [@exclave_if_stack a]
  ;;]
end

external set
  : ('a : any mod external64).
  ('a t[@local_opt]) @ write -> 'a -> unit
  @@ portable
  = "%unsafe_set_ptr"
[@@layout_poly]

[%%template
[@@@kind.default k = s_kinds]

let swap a b = (Addr.swap [@kind k] [@inlined]) a b]

[%%template
[@@@mode.default l = (global, local)]

let of_imm imm = (Addr.of_imm [@mode l] [@inlined]) imm [@exclave_if_local l]

let of_idx_imm obj idx =
  (Addr.of_idx_imm [@mode l] [@inlined]) obj idx [@exclave_if_local l]
;;]

[%%template
[@@@mode.default l = (global, local), v = (read_write, write, read)]

let of_ref ref = (Addr.of_ref [@mode l v] [@inlined]) ref [@exclave_if_local l]]

external modify
  : ('a : any).
  ('a t[@local_opt]) @ write -> 'a -> unit
  @@ portable
  = "%unsafe_set_ptr"
[@@layout_poly]

[%%template
[@@@kind.default k = (s_kinds, value_or_null mod external64)]

let swap_modify a b = (Addr.swap_modify [@kind k] [@inlined]) a b]]
