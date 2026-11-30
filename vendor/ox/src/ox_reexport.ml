(* Re-export everything from [Ox_kernel] except [Idx], [Ptr], [Addr], and [Slice], which
   are redefined in [Ox] to fill in [Native_witness.t] arguments. *)

include struct
  open Ox_kernel
  module Box = Box
  module Boxed = Boxed
  module Sized = Sized
  module Vnit = Vnit
  module I8 = I8
  module U8 = U8
  module I16 = I16
  module U16 = U16
  module I32 = I32
  module U32 = U32
  module I64 = I64
  module U64 = U64
  module Isize = Isize
  module F32 = F32
  module F64 = F64
end
