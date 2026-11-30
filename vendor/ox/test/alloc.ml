include Ox_kernel_test.Alloc
include Definitions

module Ext = struct
  let n = Native_witness.t

  include functor Ext
end
