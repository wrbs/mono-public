(* [Ox] re-exports everything from [Ox_kernel], but with [Native_witness_kernel.t]
   arguments filled in for [Idx], [Ptr], [Addr], and [Slice]. It also re-exports [Mem] and
   [Buf]. *)

open struct
  module Redefined = struct
    module Idx = Idx
    module Ptr = Ptr
    module Addr = Addr
    module Slice = Slice
  end
end

include Ox_kernel
include Redefined
module Mem = Mem
module Buf = Buf

module Private = struct
  (** These modules are exposed only to help check exhaustiveness of tests *)

  module Ptr_intf = Ptr_intf
  module Addr_intf = Addr_intf
  module Slice_intf = Slice_intf
  module Mem_intf = Mem_intf
  module Buf_intf = Buf_intf
end

type mem = Mem.t
type buf = Buf.t
