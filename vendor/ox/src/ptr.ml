open! Base
open! Ox_reexport
include Ox_kernel.Ptr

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

include Ptr_intf.Definitions.With_i (I64)

module type Mut = Ptr_intf.Definitions.Mut

module Ext = struct
  include Ext

  let[@inline] create x = (create [@inlined]) Native_witness.t x
  let[@inline] to_raw_address t = (to_raw_address [@inlined]) Native_witness.t t
  let[@inline] null () = (null [@inlined]) Native_witness.t

  module Imm = struct
    include Imm

    let[@inline] create x = (Imm.create [@inlined]) Native_witness.t x
    let[@inline] to_raw_address t = (Imm.to_raw_address [@inlined]) Native_witness.t t
    let[@inline] null () = (Imm.null [@inlined]) Native_witness.t

    [@@@mode.default v = (read_write, read, write, immutable)]

    external reinterpret_kind
      : ('a : any) ('b : any).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"

    let[@inline] reinterpret_kind t = (reinterpret_kind [@mode v]) t [@exclave_if_local l]
    [@@mode v = v, l = local]
    ;;
  end

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  external reinterpret_kind
    : ('a : any) ('b : any).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"

  let[@inline] reinterpret_kind t = (reinterpret_kind [@mode v]) t [@exclave_if_local l]
  [@@mode v = v, l = local]
  ;;

  [@@@kind.default k = s_kinds]
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] magic_with_bigarray1 arr ~f =
    (magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) Native_witness.t arr ~f
  ;;

  let[@inline] with_bigstring buf ~f =
    (with_bigstring [@kind k] [@mode v o u] [@inlined]) Native_witness.t buf ~f
  ;;]
end

[%%template
[@@@mode.default l = (global, local)]
[@@@mode.default v = (read_write, read, write)]

let[@inline] reinterpret_value obj =
  (reinterpret_value [@mode l v] [@inlined]) Native_witness.t obj [@exclave_if_local l]
;;

let[@inline] to_ext t =
  (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
;;]

module Imm = struct
  include Imm

  [@@@mode.default v = (read_write, read, write, immutable)]

  external reinterpret_kind
    : ('a : any) ('b : any).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"

  let[@inline] reinterpret_kind t = (reinterpret_kind [@mode v]) t [@exclave_if_local l]
  [@@mode v = v, l = local]
  ;;

  [@@@mode.default l = (global, local)]

  let[@inline] reinterpret_value obj =
    (reinterpret_value [@mode l v] [@inlined]) Native_witness.t obj [@exclave_if_local l]
  ;;

  let[@inline] to_ext t =
    (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
  ;;
end

[%%template
[@@@mode.default v = (read_write, read, write)]

external reinterpret_kind
  : ('a : any) ('b : any).
  ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
  @@ portable
  = "%identity"

let[@inline] reinterpret_kind t = (reinterpret_kind [@mode v]) t [@exclave_if_local l]
[@@mode v = v, l = local]
;;

[@@@kind.default k = s_kinds]
[@@@mode.default o = (many, once), u = (aliased, unique)]

let[@inline] magic_with_bigarray1 arr ~f =
  (magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) Native_witness.t arr ~f
;;]

module Isize = struct
  include Isize
  include Ptr_intf.Definitions.With_i (Ox_kernel.Isize)

  module Ext = struct
    include Ext

    let[@inline] create x = (create [@inlined]) Native_witness.t x
    let[@inline] to_raw_address t = (to_raw_address [@inlined]) Native_witness.t t
    let[@inline] null () = (null [@inlined]) Native_witness.t

    module Imm = struct
      include Imm

      let[@inline] create x = (Imm.create [@inlined]) Native_witness.t x
      let[@inline] to_raw_address t = (Imm.to_raw_address [@inlined]) Native_witness.t t
      let[@inline] null () = (Imm.null [@inlined]) Native_witness.t

      [@@@mode.default v = (read_write, read, write, immutable)]

      external reinterpret_kind
        : ('a : any) ('b : any).
        ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
        @@ portable
        = "%identity"

      let[@inline] reinterpret_kind t =
        (reinterpret_kind [@mode v]) t [@exclave_if_local l]
      [@@mode v = v, l = local]
      ;;
    end

    [%%template
    [@@@mode.default v = (read_write, read, write)]

    external reinterpret_kind
      : ('a : any) ('b : any).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"

    let[@inline] reinterpret_kind t = (reinterpret_kind [@mode v]) t [@exclave_if_local l]
    [@@mode v = v, l = local]
    ;;

    [@@@kind.default k = s_kinds]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] magic_with_bigarray1 arr ~f =
      (magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) Native_witness.t arr ~f
    ;;

    let[@inline] with_bigstring buf ~f =
      (with_bigstring [@kind k] [@mode v o u] [@inlined]) Native_witness.t buf ~f
    ;;]
  end

  [%%template
  [@@@mode.default l = (global, local)]
  [@@@mode.default v = (read_write, read, write)]

  let[@inline] reinterpret_value obj =
    (reinterpret_value [@mode l v] [@inlined]) Native_witness.t obj [@exclave_if_local l]
  ;;

  let[@inline] to_ext t =
    (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
  ;;]

  module Imm = struct
    include Imm

    [@@@mode.default v = (read_write, read, write, immutable)]

    external reinterpret_kind
      : ('a : any) ('b : any).
      ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
      @@ portable
      = "%identity"

    let[@inline] reinterpret_kind t = (reinterpret_kind [@mode v]) t [@exclave_if_local l]
    [@@mode v = v, l = local]
    ;;

    [@@@mode.default l = (global, local)]

    let[@inline] reinterpret_value obj =
      (reinterpret_value [@mode l v] [@inlined])
        Native_witness.t
        obj [@exclave_if_local l]
    ;;

    let[@inline] to_ext t =
      (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
    ;;
  end

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  external reinterpret_kind
    : ('a : any) ('b : any).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ portable
    = "%identity"

  let[@inline] reinterpret_kind t = (reinterpret_kind [@mode v]) t [@exclave_if_local l]
  [@@mode v = v, l = local]
  ;;

  [@@@kind.default k = s_kinds]
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] magic_with_bigarray1 arr ~f =
    (magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) Native_witness.t arr ~f
  ;;]
end]
