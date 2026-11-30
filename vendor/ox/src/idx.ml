open! Base
open! Ox_reexport
include Ox_kernel.Idx

let to_raw_bits = [%eta (to_raw_bits [@inlined]) Native_witness.t _]
let unsafe_create = [%eta (unsafe_create [@inlined]) Native_witness.t _]

module Imm = struct
  include Imm

  let to_raw_bits = [%eta (Imm.to_raw_bits [@inlined]) Native_witness.t _]
  let unsafe_create = [%eta (Imm.unsafe_create [@inlined]) Native_witness.t _]
end

module Isize = struct
  include Isize

  let to_raw_bits = [%eta (to_raw_bits [@inlined]) Native_witness.t _]
  let unsafe_create = [%eta (unsafe_create [@inlined]) Native_witness.t _]

  module Imm = struct
    include Imm

    let to_raw_bits = [%eta (Imm.to_raw_bits [@inlined]) Native_witness.t _]
    let unsafe_create = [%eta (Imm.unsafe_create [@inlined]) Native_witness.t _]
  end
end
