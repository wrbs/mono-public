open! Core

module Stable = struct
  module V1 = struct
    type t =
      { for_all_deserializers : Deserialization_requirement.Stable.V1.t
      ; for_current_deserializers : Deserialization_requirement.Stable.V1.t
      }
    [@@deriving bin_io, compare ~localize, hash, sexp]
  end
end

include Stable.V1
