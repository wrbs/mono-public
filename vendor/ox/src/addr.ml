open! Base
open! Ox_reexport
include Ox_kernel.Addr
include Addr_intf.Definitions

module Ext = struct
  include Ext

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let[@inline] of_void x =
    (Ext.of_void [@mode l v] [@inlined]) Native_witness.t x [@exclave_if_local l]
  ;;]

  module Imm = struct
    include Imm

    [%%template
    [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

    let[@inline] of_void x =
      (Ext.Imm.of_void [@mode l v] [@inlined]) Native_witness.t x [@exclave_if_local l]
    ;;]
  end
end

[%%template
[@@@mode.default l = (global, local), v = (read_write, read, write)]

let[@inline] to_ext t =
  (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
;;]

module Imm = struct
  include Imm

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

  let[@inline] to_ext t =
    (to_ext [@mode l v] [@inlined]) Native_witness.t t [@exclave_if_local l]
  ;;]
end
