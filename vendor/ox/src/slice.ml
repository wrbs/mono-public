open! Base
open! Ox_reexport
include Ox_kernel.Slice
module Bigarray_kind = Slice_intf.Definitions.Bigarray_kind

[%%template
[@@@kind_set.define
  s_kinds_non_void_non_value
  = ( base_non_value
    , bits8
    , bits16
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

[@@@kind_set.define
  s_kinds_non_void = (s_kinds_non_void_non_value, value_or_null, word & value_or_null)]

[@@@kind_set.define s_kinds = (s_kinds_non_void, void)]

include Slice_intf.Definitions.With_i (I64)

module Ext = struct
  include Ext

  let[@inline] empty () = (Ext.empty [@inlined]) Native_witness.t ()

  module Imm = struct
    include Imm

    let[@inline] empty () = (Ext.Imm.empty [@inlined]) Native_witness.t ()
  end

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default v = (read_write, read, write)]
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] with_bigarray1 kind arr ~f =
    (Ext.with_bigarray1 [@kind k] [@mode v o u] [@inlined]) Native_witness.t kind arr ~f
  ;;

  let[@inline] with_bigstring buf ~f =
    (Ext.with_bigstring [@kind k] [@mode v o u] [@inlined]) Native_witness.t buf ~f
  ;;]
end

module Imm = struct
  include Imm

  [%%template
  [@@@mode.default l = (global, local)]
  [@@@mode.default v = (read_write, read, write, immutable)]

  let[@inline] to_ext t =
    (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
  ;;]
end

[%%template
[@@@kind.default k = s_kinds]
[@@@mode.default v = (read_write, read, write)]
[@@@mode.default o = (many, once), u = (aliased, unique)]

let[@inline] with_bigarray1 kind arr ~f =
  (with_bigarray1 [@kind k] [@mode v o u] [@inlined]) Native_witness.t kind arr ~f
;;]

[%%template
[@@@mode.default l = (global, local), v = (read_write, read, write)]

let[@inline] to_ext t =
  (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
;;]

module Isize = struct
  include Isize
  module Bigarray_kind = Slice_intf.Definitions.Bigarray_kind
  include Slice_intf.Definitions.With_i (Ox_kernel.Isize)

  module Ext = struct
    include Ext

    let[@inline] empty () = (Ext.empty [@inlined]) Native_witness.t ()

    module Imm = struct
      include Imm

      let[@inline] empty () = (Ext.Imm.empty [@inlined]) Native_witness.t ()
    end

    [%%template
    [@@@kind.default k = s_kinds]
    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] with_bigarray1 kind arr ~f =
      (Ext.with_bigarray1 [@kind k] [@mode v o u] [@inlined]) Native_witness.t kind arr ~f
    ;;

    let[@inline] with_bigstring buf ~f =
      (Ext.with_bigstring [@kind k] [@mode v o u] [@inlined]) Native_witness.t buf ~f
    ;;]
  end

  module Imm = struct
    include Imm

    [%%template
    [@@@mode.default l = (global, local)]
    [@@@mode.default v = (read_write, read, write, immutable)]

    let[@inline] to_ext t =
      (to_ext [@mode v l] [@inlined]) Native_witness.t t [@exclave_if_local l]
    ;;]
  end

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default v = (read_write, read, write)]
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] with_bigarray1 kind arr ~f =
    (with_bigarray1 [@kind k] [@mode v o u] [@inlined]) Native_witness.t kind arr ~f
  ;;]

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let[@inline] to_ext t =
    (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
  ;;]
end]
