open Core

module Stable = struct
  module V1 = struct
    type t =
      | Rpc
      | One_way
      | Streaming_rpc
    [@@deriving
      bin_io ~localize
      , compare ~localize
      , equal ~localize
      , globalize
      , hash
      , sexp
      , stable_witness]

    let%expect_test _ =
      print_endline [%bin_digest: t];
      [%expect {| 7a08c3cb8ab1436068af4c597e714cde |}]
    ;;
  end
end

type t = Stable.V1.t =
  | Rpc
  | One_way
  | Streaming_rpc
[@@deriving equal ~localize, globalize, sexp_of, variants]

let of_just_digests (just_digests : Rpc_shapes.Just_digests.t) : t or_null =
  match just_digests with
  | Rpc _ -> This Rpc
  | One_way _ -> This One_way
  | Streaming_rpc _ -> This Streaming_rpc
  | Unknown -> Null
;;
