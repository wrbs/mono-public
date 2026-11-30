open! Core.Core_stable

module Stable = struct
  module V1 = struct
    type t =
      | All_must_be_deserialized
      | At_least_one_must_be_deserialized
      | No_requirement
    [@@deriving bin_io, compare ~localize, hash, sexp]
  end
end

include Stable.V1
