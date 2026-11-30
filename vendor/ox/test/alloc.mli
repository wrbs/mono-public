open Ox

include module type of struct
  include Ox_kernel_test.Alloc.Definitions
end

module Ext :
  S_with_imm
  with type ('a : any) t := 'a Slice.Ext.t
   and type ('a : any) Imm.t := 'a Slice.Ext.Imm.t
