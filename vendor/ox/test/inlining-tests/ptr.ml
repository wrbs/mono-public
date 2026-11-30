open! Base
open! Ox

[%%template
[@@@mode.default v = (read_write, immutable)]

module type [@kind ptr_kind = (value_or_null & bits64, bits64)] S = Ptr.S
[@kind ptr_kind] [@mode v]

module type External = Ptr.External [@mode v]
module type Generic = Ptr.Generic [@mode v]]

module type Mut = Ptr.Mut

[%%template
[@@@kind_set.define ext_kinds = (base_or_null, bits8, bits16, void, bits64 & bits64)]

[@@@kind_set.define
  s_kinds
  = ( ext_kinds
    , value_or_null & value_or_null
    , value_or_null & bits64
    , word & value_or_null
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

module Ext = struct
  type ('a : any) t : bits64 mod external_ many stateless unyielding with 'a =
    'a Ptr.Ext.t

  let[@inline] create x = (Ptr.Ext.create [@inlined]) x
  let[@inline] to_raw_address t = (Ptr.Ext.to_raw_address [@inlined]) t
  let[@inline] equal_address a b = (Ptr.Ext.equal_address [@inlined]) a b

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.t -> ('c, _) Idx.t) =
    (Ptr.Ext.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
  ;;]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let advance t ~by =
    (Ptr.Ext.advance [@kind k] [@mode l v] [@inlined]) t ~by [@exclave_if_local l]
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read)]

  external unsafe_get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ext_ptr"
  [@@layout_poly]]

  [%%template
  [@@@kind.default k = s_kinds]

  let array_element_size_in_bytes t =
    (Ptr.Ext.array_element_size_in_bytes [@kind k] [@inlined]) t
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  external reinterpret_type
    : ('a : k) ('b : k).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"
  [@@kind k = s_kinds]

  external reinterpret_kind
    : ('a : any) ('b : any).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"

  [@@@mode.default l = local]

  let reinterpret_kind t =
    (Ptr.Ext.reinterpret_kind [@mode l v] [@inlined]) t [@exclave_if_local l]
  ;;]

  let null () = (Ptr.Ext.null [@inlined]) ()
  let is_null t = (Ptr.Ext.is_null [@inlined]) t

  module Destruct = struct
    type ('a : any) t = 'a Ptr.Ext.Destruct.t =
      | T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.t -> 'a t
    [@@unboxed]

    let idx t = (Ptr.Ext.Destruct.idx [@inlined]) t
  end

  module Imm = struct
    type ('a : any) t = 'a Ptr.Ext.Imm.t

    let[@inline] create x = (Ptr.Ext.Imm.create [@inlined]) x
    let[@inline] to_raw_address t = (Ptr.Ext.Imm.to_raw_address [@inlined]) t
    let[@inline] equal_address a b = (Ptr.Ext.Imm.equal_address [@inlined]) a b

    [%%template
    [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

    let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.Imm.t -> ('c, _) Idx.Imm.t) =
      (Ptr.Ext.Imm.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
    ;;]

    [%%template
    [@@@kind.default k = s_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

    let advance t ~by =
      (Ptr.Ext.Imm.advance [@kind k] [@mode l v] [@inlined]) t ~by [@exclave_if_local l]
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read, write, immutable)]

    external unsafe_get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      @@ portable
      = "%unsafe_get_ext_ptr_imm"
    [@@layout_poly]]

    [%%template
    [@@@kind.default k = s_kinds]

    let array_element_size_in_bytes t =
      (Ptr.Ext.Imm.array_element_size_in_bytes [@kind k] [@inlined]) t
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read, write, immutable)]

    external reinterpret_type
      : ('a : k) ('b : k).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"
    [@@kind k = s_kinds]

    external reinterpret_kind
      : ('a : any) ('b : any).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"

    [@@@mode.default l = local]

    let reinterpret_kind t =
      (Ptr.Ext.Imm.reinterpret_kind [@mode l v] [@inlined]) t [@exclave_if_local l]
    ;;]

    let null () = (Ptr.Ext.Imm.null [@inlined]) ()
    let is_null t = (Ptr.Ext.Imm.is_null [@inlined]) t

    module Destruct = struct
      type ('a : any) t = 'a Ptr.Ext.Imm.Destruct.t =
        | T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.Imm.t -> 'a t
      [@@unboxed]

      let idx t = (Ptr.Ext.Imm.Destruct.idx [@inlined]) t
    end
  end

  external unsafe_set
    : ('a : any mod external64).
    ('a t[@local_opt]) @ write -> 'a -> unit
    @@ portable
    = "%unsafe_set_ext_ptr"
  [@@layout_poly]

  [%%template
  [@@@kind.default k = s_kinds]

  let unsafe_swap a b = (Ptr.Ext.unsafe_swap [@kind k] [@inlined]) a b]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default v = (read_write, read, write), o = (many, once), u = (aliased, unique)]

  let magic_with_bigarray1 arr ~f =
    (Ptr.Ext.magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) arr ~f
  ;;

  let with_bigstring buf ~f =
    (Ptr.Ext.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f
  ;;]

  [%%template
  [@@@mode.default l = (global, local)]

  let of_imm imm = (Ptr.Ext.of_imm [@mode l] [@inlined]) imm [@exclave_if_local l]]
end

type ('a : any) t = 'a Ptr.t

[%%template
[@@@mode.default l = (global, local), v = (read_write, read, write)]

let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.t -> ('c, _) Idx.t) =
  (Ptr.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
;;

let of_ext t = (Ptr.of_ext [@mode l v] [@inlined]) t [@exclave_if_local l]
let of_idx obj idx = (Ptr.of_idx [@mode l v] [@inlined]) obj idx [@exclave_if_local l]
let to_ext t = (Ptr.to_ext [@mode l v] [@inlined]) t [@exclave_if_local l]

let reinterpret_value obj =
  (Ptr.reinterpret_value [@mode l v] [@inlined]) obj [@exclave_if_local l]
;;

let of_box boxed obj = (Ptr.of_box [@mode l v] [@inlined]) boxed obj [@exclave_if_local l]]

[%%template
[@@@kind.default k = s_kinds]
[@@@mode.default l = (global, local), v = (read_write, read, write)]

let advance t ~by =
  (Ptr.advance [@kind k] [@mode l v] [@inlined]) t ~by [@exclave_if_local l]
;;]

[%%template
[@@@mode.default v = (read_write, read)]

external unsafe_get
  : ('a : any).
  ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
  @@ portable
  = "%unsafe_get_ptr"
[@@layout_poly]]

[%%template
[@@@kind.default k = s_kinds]

let array_element_size_in_bytes t =
  (Ptr.array_element_size_in_bytes [@kind k] [@inlined]) t
;;]

[%%template
[@@@mode.default v = (read_write, read, write)]

external reinterpret_type
  : ('a : k) ('b : k).
  ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
  @@ portable
  = "%identity"
[@@kind k = s_kinds]

external reinterpret_kind
  : ('a : any) ('b : any).
  ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
  @@ portable
  = "%identity"

[@@@mode.default l = local]

let reinterpret_kind t =
  (Ptr.reinterpret_kind [@mode l v] [@inlined]) t [@exclave_if_local l]
;;]

let null () = (Ptr.null [@inlined]) ()
let is_null t = (Ptr.is_null [@inlined]) t

module Destruct = struct
  type ('a : any) t = 'a Ptr.Destruct.t =
    | T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.t -> 'a t
  [@@unboxed]

  let idx t = (Ptr.Destruct.idx [@inlined]) t
end

module Imm = struct
  type ('a : any) t = 'a Ptr.Imm.t

  module Destruct = struct
    type ('a : any) t = 'a Ptr.Imm.Destruct.t =
      | T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.Imm.t -> 'a t
    [@@unboxed]

    let idx t = (Ptr.Imm.Destruct.idx [@inlined]) t
  end

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

  let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.Imm.t -> ('c, _) Idx.Imm.t) =
    (Ptr.Imm.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
  ;;

  let of_ext t = (Ptr.Imm.of_ext [@mode l v] [@inlined]) t [@exclave_if_local l]

  let of_idx obj idx =
    (Ptr.Imm.of_idx [@mode l v] [@inlined]) obj idx [@exclave_if_local l]
  ;;

  let to_ext t = (Ptr.Imm.to_ext [@mode l v] [@inlined]) t [@exclave_if_local l]

  let reinterpret_value obj =
    (Ptr.Imm.reinterpret_value [@mode l v] [@inlined]) obj [@exclave_if_local l]
  ;;

  let of_box boxed obj =
    (Ptr.Imm.of_box [@mode l v] [@inlined]) boxed obj [@exclave_if_local l]
  ;;]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

  let advance t ~by =
    (Ptr.Imm.advance [@kind k] [@mode l v] [@inlined]) t ~by [@exclave_if_local l]
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write, immutable)]

  external unsafe_get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ptr_imm"
  [@@layout_poly]]

  [%%template
  [@@@kind.default k = s_kinds]

  let array_element_size_in_bytes t =
    (Ptr.Imm.array_element_size_in_bytes [@kind k] [@inlined]) t
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write, immutable)]

  external reinterpret_type
    : ('a : k) ('b : k).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"
  [@@kind k = s_kinds]

  external reinterpret_kind
    : ('a : any) ('b : any).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"

  [@@@mode.default l = local]

  let reinterpret_kind t =
    (Ptr.Imm.reinterpret_kind [@mode l v] [@inlined]) t [@exclave_if_local l]
  ;;]

  let null () = (Ptr.Imm.null [@inlined]) ()
  let is_null t = (Ptr.Imm.is_null [@inlined]) t
end

external unsafe_set
  : ('a : any mod external64).
  ('a t[@local_opt]) @ write -> 'a -> unit
  @@ portable
  = "%unsafe_set_ptr"
[@@layout_poly]

[%%template
[@@@kind.default k = s_kinds]

let unsafe_swap a b = (Ptr.unsafe_swap [@kind k] [@inlined]) a b

[@@@mode.default v = (read_write, read, write), o = (many, once), u = (aliased, unique)]

let magic_with_bigarray1 arr ~f =
  (Ptr.magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) arr ~f
;;

let with_bigstring buf ~f = (Ptr.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f]

[%%template
[@@@mode.default l = (global, local)]

let of_imm imm = (Ptr.of_imm [@mode l] [@inlined]) imm [@exclave_if_local l]

let of_idx_imm obj idx =
  (Ptr.of_idx_imm [@mode l] [@inlined]) obj idx [@exclave_if_local l]
;;]

external unsafe_modify
  : ('a : any).
  ('a t[@local_opt]) @ write -> 'a -> unit
  @@ portable
  = "%unsafe_set_ptr"
[@@layout_poly]

[%%template
[@@@kind.default k = (s_kinds, value_or_null mod external64)]

let unsafe_swap_modify a b = (Ptr.unsafe_swap_modify [@kind k] [@inlined]) a b]

module Isize = struct
  [%%template
  [@@@mode.default v = (read_write, immutable)]

  module type [@kind ptr_kind = (value_or_null & bits64, bits64)] S = Ptr.Isize.S
  [@kind ptr_kind] [@mode v]

  module type External = Ptr.Isize.External [@mode v]
  module type Generic = Ptr.Isize.Generic [@mode v]]

  module Ext = struct
    type ('a : any) t : bits64 mod external_ many stateless unyielding with 'a =
      'a Ptr.Isize.Ext.t

    let[@inline] create x = (Ptr.Isize.Ext.create [@inlined]) x
    let[@inline] to_raw_address t = (Ptr.Isize.Ext.to_raw_address [@inlined]) t
    let[@inline] equal_address a b = (Ptr.Isize.Ext.equal_address [@inlined]) a b

    [%%template
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.t -> ('c, _) Idx.t) =
      (Ptr.Isize.Ext.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
    ;;]

    [%%template
    [@@@kind.default k = s_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    let advance t ~by =
      (Ptr.Isize.Ext.advance [@kind k] [@mode l v] [@inlined]) t ~by [@exclave_if_local l]
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read)]

    external unsafe_get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      @@ portable
      = "%unsafe_get_ext_ptr"
    [@@layout_poly]]

    [%%template
    [@@@kind.default k = s_kinds]

    let array_element_size_in_bytes t =
      (Ptr.Isize.Ext.array_element_size_in_bytes [@kind k] [@inlined]) t
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read, write)]

    external reinterpret_type
      : ('a : k) ('b : k).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"
    [@@kind k = s_kinds]

    external reinterpret_kind
      : ('a : any) ('b : any).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"

    [@@@mode.default l = local]

    let reinterpret_kind t =
      (Ptr.Isize.Ext.reinterpret_kind [@mode l v] [@inlined]) t [@exclave_if_local l]
    ;;]

    let null () = (Ptr.Isize.Ext.null [@inlined]) ()
    let is_null t = (Ptr.Isize.Ext.is_null [@inlined]) t

    module Destruct = struct
      type ('a : any) t = 'a Ptr.Isize.Ext.Destruct.t =
        | T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.t -> 'a t
      [@@unboxed]

      let idx t = (Ptr.Isize.Ext.Destruct.idx [@inlined]) t
    end

    module Imm = struct
      type ('a : any) t = 'a Ptr.Isize.Ext.Imm.t

      let[@inline] create x = (Ptr.Isize.Ext.Imm.create [@inlined]) x
      let[@inline] to_raw_address t = (Ptr.Isize.Ext.Imm.to_raw_address [@inlined]) t
      let[@inline] equal_address a b = (Ptr.Isize.Ext.Imm.equal_address [@inlined]) a b

      [%%template
      [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

      let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.Imm.t -> ('c, _) Idx.Imm.t) =
        (Ptr.Isize.Ext.Imm.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
      ;;]

      [%%template
      [@@@kind.default k = s_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

      let advance t ~by =
        (Ptr.Isize.Ext.Imm.advance [@kind k] [@mode l v] [@inlined])
          t
          ~by [@exclave_if_local l]
      ;;]

      [%%template
      [@@@mode.default v = (read_write, read, write, immutable)]

      external unsafe_get
        : ('a : any).
        ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
        @@ portable
        = "%unsafe_get_ext_ptr_imm"
      [@@layout_poly]]

      [%%template
      [@@@kind.default k = s_kinds]

      let array_element_size_in_bytes t =
        (Ptr.Isize.Ext.Imm.array_element_size_in_bytes [@kind k] [@inlined]) t
      ;;]

      [%%template
      [@@@mode.default v = (read_write, read, write, immutable)]

      external reinterpret_type
        : ('a : k) ('b : k).
        ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
        @@ portable
        = "%identity"
      [@@kind k = s_kinds]

      external reinterpret_kind
        : ('a : any) ('b : any).
        ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
        @@ portable
        = "%identity"

      [@@@mode.default l = local]

      let reinterpret_kind t =
        (Ptr.Isize.Ext.Imm.reinterpret_kind [@mode l v] [@inlined])
          t [@exclave_if_local l]
      ;;]

      let null () = (Ptr.Isize.Ext.Imm.null [@inlined]) ()
      let is_null t = (Ptr.Isize.Ext.Imm.is_null [@inlined]) t

      module Destruct = struct
        type ('a : any) t = 'a Ptr.Isize.Ext.Imm.Destruct.t =
          | T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.Imm.t -> 'a t
        [@@unboxed]

        let idx t = (Ptr.Isize.Ext.Imm.Destruct.idx [@inlined]) t
      end
    end

    external unsafe_set
      : ('a : any mod external64).
      ('a t[@local_opt]) @ write -> 'a -> unit
      @@ portable
      = "%unsafe_set_ext_ptr"
    [@@layout_poly]

    [%%template
    [@@@kind.default k = s_kinds]

    let unsafe_swap a b = (Ptr.Isize.Ext.unsafe_swap [@kind k] [@inlined]) a b]

    [%%template
    [@@@kind.default k = s_kinds]

    [@@@mode.default
      v = (read_write, read, write), o = (many, once), u = (aliased, unique)]

    let magic_with_bigarray1 arr ~f =
      (Ptr.Isize.Ext.magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) arr ~f
    ;;

    let with_bigstring buf ~f =
      (Ptr.Isize.Ext.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f
    ;;]

    [%%template
    [@@@mode.default l = (global, local)]

    let of_imm imm = (Ptr.Isize.Ext.of_imm [@mode l] [@inlined]) imm [@exclave_if_local l]]
  end

  type ('a : any) t = 'a Ptr.Isize.t

  module Destruct = struct
    type ('a : any) t = 'a Ptr.Isize.Destruct.t =
      | T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.t -> 'a t
    [@@unboxed]

    let idx t = (Ptr.Isize.Destruct.idx [@inlined]) t
  end

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.t -> ('c, _) Idx.t) =
    (Ptr.Isize.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
  ;;

  let of_ext t = (Ptr.Isize.of_ext [@mode l v] [@inlined]) t [@exclave_if_local l]

  let of_idx obj idx =
    (Ptr.Isize.of_idx [@mode l v] [@inlined]) obj idx [@exclave_if_local l]
  ;;

  let to_ext t = (Ptr.Isize.to_ext [@mode l v] [@inlined]) t [@exclave_if_local l]

  let reinterpret_value obj =
    (Ptr.Isize.reinterpret_value [@mode l v] [@inlined]) obj [@exclave_if_local l]
  ;;

  let of_box boxed obj =
    (Ptr.Isize.of_box [@mode l v] [@inlined]) boxed obj [@exclave_if_local l]
  ;;]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let advance t ~by =
    (Ptr.Isize.advance [@kind k] [@mode l v] [@inlined]) t ~by [@exclave_if_local l]
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read)]

  external unsafe_get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ptr"
  [@@layout_poly]]

  [%%template
  [@@@kind.default k = s_kinds]

  let array_element_size_in_bytes t =
    (Ptr.Isize.array_element_size_in_bytes [@kind k] [@inlined]) t
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  external reinterpret_type
    : ('a : k) ('b : k).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"
  [@@kind k = s_kinds]

  external reinterpret_kind
    : ('a : any) ('b : any).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"

  [@@@mode.default l = local]

  let reinterpret_kind t =
    (Ptr.Isize.reinterpret_kind [@mode l v] [@inlined]) t [@exclave_if_local l]
  ;;]

  let null () = (Ptr.Isize.null [@inlined]) ()
  let is_null t = (Ptr.Isize.is_null [@inlined]) t

  module Imm = struct
    type ('a : any) t = 'a Ptr.Isize.Imm.t

    module Destruct = struct
      type ('a : any) t = 'a Ptr.Isize.Imm.Destruct.t =
        | T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.Imm.t -> 'a t
      [@@unboxed]

      let idx t = (Ptr.Isize.Imm.Destruct.idx [@inlined]) t
    end

    [%%template
    [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

    let deepen t ~(f : ('c : value_or_null). ('c, _) Idx.Imm.t -> ('c, _) Idx.Imm.t) =
      (Ptr.Isize.Imm.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
    ;;

    let of_ext t = (Ptr.Isize.Imm.of_ext [@mode l v] [@inlined]) t [@exclave_if_local l]

    let of_idx obj idx =
      (Ptr.Isize.Imm.of_idx [@mode l v] [@inlined]) obj idx [@exclave_if_local l]
    ;;

    let to_ext t = (Ptr.Isize.Imm.to_ext [@mode l v] [@inlined]) t [@exclave_if_local l]

    let reinterpret_value obj =
      (Ptr.Isize.Imm.reinterpret_value [@mode l v] [@inlined]) obj [@exclave_if_local l]
    ;;

    let of_box boxed obj =
      (Ptr.Isize.Imm.of_box [@mode l v] [@inlined]) boxed obj [@exclave_if_local l]
    ;;]

    [%%template
    [@@@kind.default k = s_kinds]
    [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

    let advance t ~by =
      (Ptr.Isize.Imm.advance [@kind k] [@mode l v] [@inlined]) t ~by [@exclave_if_local l]
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read, write, immutable)]

    external unsafe_get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      @@ portable
      = "%unsafe_get_ptr_imm"
    [@@layout_poly]]

    [%%template
    [@@@kind.default k = s_kinds]

    let array_element_size_in_bytes t =
      (Ptr.Isize.Imm.array_element_size_in_bytes [@kind k] [@inlined]) t
    ;;]

    [%%template
    [@@@mode.default v = (read_write, read, write, immutable)]

    external reinterpret_type
      : ('a : k) ('b : k).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"
    [@@kind k = s_kinds]

    external reinterpret_kind
      : ('a : any) ('b : any).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"

    [@@@mode.default l = local]

    let reinterpret_kind t =
      (Ptr.Isize.Imm.reinterpret_kind [@mode l v] [@inlined]) t [@exclave_if_local l]
    ;;]

    let null () = (Ptr.Isize.Imm.null [@inlined]) ()
    let is_null t = (Ptr.Isize.Imm.is_null [@inlined]) t
  end

  external unsafe_set
    : ('a : any mod external64).
    ('a t[@local_opt]) @ write -> 'a -> unit
    @@ portable
    = "%unsafe_set_ptr"
  [@@layout_poly]

  [%%template
  [@@@kind.default k = s_kinds]

  let unsafe_swap a b = (Ptr.Isize.unsafe_swap [@kind k] [@inlined]) a b

  [@@@mode.default v = (read_write, read, write), o = (many, once), u = (aliased, unique)]

  let magic_with_bigarray1 arr ~f =
    (Ptr.Isize.magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) arr ~f
  ;;

  let with_bigstring buf ~f =
    (Ptr.Isize.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f
  ;;]

  [%%template
  [@@@mode.default l = (global, local)]

  let of_imm imm = (Ptr.Isize.of_imm [@mode l] [@inlined]) imm [@exclave_if_local l]

  let of_idx_imm obj idx =
    (Ptr.Isize.of_idx_imm [@mode l] [@inlined]) obj idx [@exclave_if_local l]
  ;;]

  external unsafe_modify
    : ('a : any).
    ('a t[@local_opt]) @ write -> 'a -> unit
    @@ portable
    = "%unsafe_set_ptr"
  [@@layout_poly]

  [%%template
  [@@@kind.default k = (s_kinds, value_or_null mod external64)]

  let unsafe_swap_modify a b = (Ptr.Isize.unsafe_swap_modify [@kind k] [@inlined]) a b]
end]
